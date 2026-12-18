// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.services

import cats.Functor
import cats.data.Ior
import cats.data.NonEmptyList
import cats.effect.Resource
import cats.effect.Sync
import cats.syntax.all.*
import clue.ResponseException
import clue.model.GraphQLError
import clue.model.GraphQLResponse
import clue.syntax.*
import lucuma.odb.data.OdbError
import org.typelevel.log4cats.Logger

case class OdbAdaptedError[D](message: String, cause: ResponseException[D])
    extends RuntimeException(message, cause)

object OdbAdaptedError:
  /** True when the ODB answered with errors. */
  def isOdbResponse(t: Throwable): Boolean = t match
    case ResponseException(_, _) => true
    case OdbAdaptedError(_, _)   => true
    case _                       => false

  /**
   * The messages of the errors the ODB answered with, one per line, or None if `t` isn't an ODB
   * response.
   */
  def message(t: Throwable): Option[String] = t match
    case OdbAdaptedError(message, _)  => message.some
    case ResponseException(errors, _) => errors.map(_.message).toList.mkString("\n").some
    case _                            => none

  /** True when the ODB answered with errors and no data, so the operation was not applied. */
  def isServerRejection(t: Throwable): Boolean = t match
    case ResponseException(_, None)                     => true
    case OdbAdaptedError(_, ResponseException(_, None)) => true
    case _                                              => false

/**
 * The result of an ODB call that was applied, together with the messages of any errors the ODB
 * answered with alongside the data. These are warnings, e.g. a notification email that could not be
 * sent after the operation itself succeeded.
 */
final case class WithWarnings[A](value: A, warnings: Option[NonEmptyList[String]])

object WithWarnings:
  given Functor[WithWarnings] with
    def map[A, B](fa: WithWarnings[A])(f: A => B): WithWarnings[B] = fa.copy(value = f(fa.value))

trait OdbApiHelper[F[_]: {Sync as F, Logger as L}](
  resetCache:       String => F[Unit],
  notifyFatalError: String => F[Unit]
):

  // In several operations we want to ignore pending obs calc errors. e.g. when clonning ond
  // applying obs to targets
  protected val ignorePendingObsCalc: PartialFunction[OdbError, Unit] =
    case _: OdbError.SequenceUnavailable =>

  extension (graphQlError: GraphQLError)
    protected def asOdbError: Option[OdbError] =
      for
        extensions <- graphQlError.extensions
        json       <- extensions(OdbError.Key)
        odbError   <- json.as[OdbError].toOption
      yield odbError

  private val adaptResponseException: PartialFunction[Throwable, Throwable] =
    case e @ ResponseException(errors, _) =>
      errors
        .traverse(_.asOdbError)
        .map(odbErrors => OdbAdaptedError(odbErrors.map(_.message).toList.mkString("\n"), e))
        .getOrElse(e)

  // we don't want to reset if there are unrecoverable errors like an incompatible schema
  private def shouldResetCache(error: Throwable): Boolean = error match {
    case ResponseException(errors, _) =>
      // This detects particular cases, which are unrecoverable
      !(errors.exists(_.message.startsWith("No field")) ||
        errors.exists(_.message.startsWith("Non-leaf field")))
    case a                            =>
      true
  }

  private def logErrorAndResetCache(e: Throwable): F[Unit] =
    val doReset = shouldResetCache(e)
    L.error(e)(s"Error in ODB API call, reset: $doReset") >>
      resetCache(e.getMessage).whenA(doReset) >>
      notifyFatalError(e.getMessage).unlessA(doReset)

  protected def raiseAndResetCache[A](e: Throwable): F[A] =
    logErrorAndResetCache(e) >> F.raiseError(e)

  extension [A](fa: F[A])
    private def adaptOdbErrors: F[A] =
      fa.adaptError(adaptResponseException)

    protected def resetCacheOnError: F[A] =
      fa.onError(logErrorAndResetCache(_))

  extension [D](fa: F[GraphQLResponse[D]])
    protected def processErrors: F[D] =
      fa.raiseGraphQLErrors.adaptOdbErrors.resetCacheOnError

    protected def processNoDataErrors: F[D] =
      fa.raiseGraphQLErrorsOnNoData.adaptOdbErrors.resetCacheOnError

    // Data with errors means the operation was applied, so the errors are returned as warnings
    // and the cache is kept. Errors without data are raised as in `processErrors`.
    protected def processWarnings: F[WithWarnings[D]] =
      fa.flatMap: response =>
        response.result match
          case Ior.Right(data)        =>
            WithWarnings(data, none).pure
          case Ior.Both(errors, data) =>
            val messages = errors.map(e => e.asOdbError.fold(e.message)(_.message))
            L.warn(s"ODB call succeeded with warnings: ${messages.mkString_("; ")}")
              .as(WithWarnings(data, messages.some))
          case Ior.Left(errors)       =>
            F.raiseError[WithWarnings[D]](ResponseException(errors, none))
              .adaptOdbErrors
              .resetCacheOnError

    protected def processErrorsVoid(
      ignore: PartialFunction[OdbError, Unit] = PartialFunction.empty
    ): F[Unit] =
      fa.flatMap: response =>
        response.errors match
          case None                                                                   =>
            F.unit
          case Some(errors) if errors.forall(_.asOdbError.exists(ignore.isDefinedAt)) =>
            F.unit
          case Some(errors)                                                           =>
            F.raiseError(ResponseException(errors, response.data))
              .adaptError(adaptResponseException)
              .onError(logErrorAndResetCache(_))

    // Errors that are all matched by `keep` are raised without resetting the cache, the caller
    // reports them; any other error resets it as usual.
    protected def processErrorsKeepingCache(keep: PartialFunction[OdbError, Unit]): F[D] =
      fa.flatMap: response =>
        (response.errors, response.data) match
          case (None, Some(d))                                                              =>
            d.pure
          case (Some(errors), data) if errors.forall(_.asOdbError.exists(keep.isDefinedAt)) =>
            F.raiseError[D](ResponseException(errors, data)).adaptError(adaptResponseException)
          case (Some(errors), data)                                                         =>
            F.raiseError[D](ResponseException(errors, data))
              .adaptError(adaptResponseException)
              .onError(logErrorAndResetCache(_))
          case (None, None)                                                                 =>
            F.raiseError[D](new RuntimeException("No data and no errors in GraphQL response"))

    protected def processErrorsIgnoring(
      ignore: PartialFunction[OdbError, Unit]
    ): F[D] =
      fa.flatMap: response =>
        (response.errors, response.data) match
          case (None, Some(d))                                                                   =>
            d.pure
          case (Some(errors), Some(d)) if errors.forall(_.asOdbError.exists(ignore.isDefinedAt)) =>
            d.pure
          case (Some(errors), data)                                                              =>
            F.raiseError[D](ResponseException(errors, data))
              .adaptError(adaptResponseException)
              .onError(logErrorAndResetCache(_))
          case (None, None)                                                                      =>
            F.raiseError[D](new RuntimeException("No data and no errors in GraphQL response"))

  extension [D](subscription: Resource[F, fs2.Stream[F, GraphQLResponse[D]]])
    protected def processErrors(
      logPrefix: String,
      ignore:    PartialFunction[OdbError, Unit] = PartialFunction.empty
    ): Resource[F, fs2.Stream[F, D]] =
      subscription.raiseFirstNoDataError
        .handleGraphQLErrors: e =>
          val re: Throwable = adaptResponseException(e)
          L.error(re)(s"[$logPrefix] Error in subscription")
            .unlessA(e.errors.forall(_.asOdbError.exists(ignore.isDefinedAt)))
        .map:
          _.onError: e =>
            fs2.Stream.eval(logErrorAndResetCache(e))
