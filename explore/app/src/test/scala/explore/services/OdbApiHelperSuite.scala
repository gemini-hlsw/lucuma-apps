// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.services

import cats.data.Ior
import cats.data.NonEmptyList
import cats.effect.IO
import cats.effect.Ref
import cats.syntax.all.*
import clue.ResponseException
import clue.model.GraphQLError
import clue.model.GraphQLResponse
import io.circe.JsonObject
import io.circe.syntax.*
import lucuma.odb.data.OdbError
import munit.CatsEffectSuite
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.noop.NoOpLogger

class OdbApiHelperSuite extends CatsEffectSuite:
  private given Logger[IO] = NoOpLogger[IO]

  private class Helper(resets: Ref[IO, List[String]])
      extends OdbApiHelper[IO](msg => resets.update(_ :+ msg), _ => IO.unit):
    def warnings[D](response: GraphQLResponse[D]): IO[WithWarnings[D]] =
      IO.pure(response).processWarnings

  private def withHelper[A](f: (Helper, Ref[IO, List[String]]) => IO[A]): IO[A] =
    Ref.of[IO, List[String]](Nil).flatMap(resets => f(Helper(resets), resets))

  private def odbError(e: OdbError): GraphQLError =
    GraphQLError(e.message, extensions = JsonObject(OdbError.Key -> e.asJson).some)

  private val EmailWarning =
    "The PI was changed, but no notification email was sent because the new PI has no email address."

  test("an ODB error's message is its message, or its errors' messages one per line"):
    val response =
      ResponseException[Int](NonEmptyList.of(GraphQLError("a"), GraphQLError("b")), none)
    assertEquals(OdbAdaptedError.message(OdbAdaptedError("adapted", response)), "adapted".some)
    assertEquals(OdbAdaptedError.message(response), "a\nb".some)
    assertEquals(OdbAdaptedError.message(new RuntimeException("boom")), none)

  test("data without errors is returned without warnings"):
    withHelper: (helper, resets) =>
      for
        result <- helper.warnings(GraphQLResponse(Ior.right(1)))
        reset  <- resets.get
      yield
        assertEquals(result, WithWarnings(1, none))
        assertEquals(reset, Nil)

  test("data with an ODB error is returned with the error's message as a warning"):
    withHelper: (helper, resets) =>
      val errors = NonEmptyList.one(odbError(OdbError.EmailSendError(EmailWarning.some)))
      for
        result <- helper.warnings(GraphQLResponse(Ior.both(errors, 1)))
        reset  <- resets.get
      yield
        assertEquals(result, WithWarnings(1, NonEmptyList.one(EmailWarning).some))
        assertEquals(reset, Nil)

  test("data with a plain GraphQL error is returned with its message as a warning"):
    withHelper: (helper, resets) =>
      val errors = NonEmptyList.of(GraphQLError("first"), GraphQLError("second"))
      for
        result <- helper.warnings(GraphQLResponse(Ior.both(errors, 1)))
        reset  <- resets.get
      yield
        assertEquals(result, WithWarnings(1, NonEmptyList.of("first", "second").some))
        assertEquals(reset, Nil)

  test("errors without data are raised as a server rejection and reset the cache"):
    withHelper: (helper, resets) =>
      val error  =
        OdbError.InvalidArgument("The specified program user must be a coinvestigator.".some)
      val errors = NonEmptyList.one(odbError(error))
      for
        result <- helper.warnings(GraphQLResponse.errors[Int](errors)).attempt
        reset  <- resets.get
      yield
        result match
          case Left(e @ OdbAdaptedError(message, _)) =>
            assertEquals(message, "The specified program user must be a coinvestigator.")
            assert(OdbAdaptedError.isServerRejection(e))
          case other                                 =>
            fail(s"Expected an OdbAdaptedError, got $other")
        assertEquals(reset, List("The specified program user must be a coinvestigator."))
