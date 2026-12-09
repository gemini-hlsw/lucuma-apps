// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.targeteditor

import boopickle.DefaultBasic.*
import cats.data.NonEmptyList
import cats.effect.IO
import cats.syntax.all.*
import crystal.*
import crystal.react.*
import crystal.react.hooks.*
import crystal.react.syntax.pot.given
import explore.events.*
import explore.model.*
import explore.model.GuideStarSelection.*
import explore.model.WorkerClients.*
import explore.model.boopickle.*
import explore.model.boopickle.CatalogPicklers.given
import explore.model.enums.AgsState
import explore.model.reusability.given
import explore.targeteditor.UseAgsCalculation.*
import japgolly.scalajs.react.*
import lucuma.ags.*
import lucuma.core.math.Angle
import lucuma.core.model.Tracking
import lucuma.react.primereact.hooks.useDebounce
import lucuma.schemas.model.syntax.minimizeEphemeris
import lucuma.ui.reusability.given
import org.typelevel.log4cats.Logger
import workers.WorkerClient

import java.time.Instant
import scala.concurrent.duration.*

/**
 * What AGS produced for an observation: the catalog candidates around the base, the analysis of
 * those candidates at the angles to test and, if the guide star was picked by hand, its state.
 * `catalogFailed` says the catalog search failed and only the observation targets were analyzed.
 */
case class AgsData(
  candidates:      Pot[Option[List[GuideStarCandidate]]],
  results:         AgsCalculationResults,
  manualGuideStar: Option[ManualGuideStar] = none,
  catalogFailed:   Boolean = false
)

object AgsData:
  val Empty: AgsData =
    AgsData(Pot.pending, AgsCalculationResults.Empty)

  private given Reusability[ManualGuideStar] = Reusability.byEq

  given Reusability[AgsData] =
    // We don't want to check every candidate, the length is enough to know if the catalog changed.
    Reusability.by: d =>
      (d.candidates.map(_.map(_.length)), d.results, d.manualGuideStar, d.catalogFailed)

object UseAgs:
  // Position-angle changes debouncing time
  private val AgsDebounceDelay: FiniteDuration = 500.millis

  /**
   * Runs guide star selection for an observation.
   */
  def useAgs(
    obsTargets:         Option[ObservationTargets],
    obsTime:            Option[Instant],
    positions:          ObsPositions,
    obsConf:            ObsConfiguration,
    guideStarSelection: View[GuideStarSelection],
    workerClients:      WorkerClients[IO]
  )(using
    Logger[IO],
    WorkerClient[IO, CatalogMessage.Request]
  ): HookResult[AgsData] =
    for
      candidates       <-
        useEffectResultWithDeps(
          (obsTime.map(SiderealDiscretizedObsTime(_, obsConf.posAngleConstraint)),
           positions.baseTracking,
           obsConf.explicitBase,
           obsConf.obsModeType,
           obsConf.guideProbe,
           obsConf.needGuideStar
          )
        ): (discretizedObsTime, oTracking, explicitBase, obsModeType, guideProbe, needsAGS) =>
          // Prefer the explicit base override as the catalog search center
          val searchTracking: Option[Tracking] =
            explicitBase.map(Tracking.constant).orElse(oTracking)

          (discretizedObsTime, obsModeType, searchTracking)
            .mapN: (discretizedObsTime, _, baseTracking) =>
              if (needsAGS)
                (for
                  _          <- obsConf.agsState.foldMap(_.async.set(AgsState.LoadingCandidates))
                  candidates <-
                    guideProbe.foldMap: gp =>
                      CatalogClient[IO]
                        .requestSingle:
                          CatalogMessage.GSRequest(
                            baseTracking.minimizeEphemeris(discretizedObsTime.obsTime),
                            discretizedObsTime.obsTime,
                            gp
                          )
                yield candidates)
                  .guarantee(obsConf.agsState.foldMap(_.async.set(AgsState.Idle)))
              else none.pure[IO]
            .getOrElse(List.empty.some.pure[IO])
      // A star picked by hand may lie outside the catalog search (area, brightness or row limit).
      // It is then looked up by id and added to the candidates, so AGS ranks it with the rest.
      // Without the inputs the catalog search needs, the candidates are an empty placeholder and
      // AGS can't run, so there is nothing to look up.
      canSearch         = obsTime.isDefined && obsConf.obsModeType.isDefined &&
                            (obsConf.explicitBase.isDefined || positions.baseTracking.isDefined)
      // Behind Altair the science targets are candidates too; they are not cached with the catalog.
      obsTargetCands    = ObservationGuideStars.candidatesFor(
                            obsConf.guideProbe,
                            obsTargets,
                            id =>
                              positions.coords.toOption.flatMap(_.toOption).flatMap(_.forTarget(id))
                          )
      obsTargetCount    = ObservationGuideStars.count(obsTargets)
      // A failed catalog search still leaves the observation targets to guide on.
      catalogFailed     = obsTargetCands.nonEmpty &&
                            candidates.value.value.fold(false, _ => true, _ => false)
      catalogPot        = candidates.value.value.fold(
                            Pot.pending,
                            t =>
                              if catalogFailed then Pot(List.empty[GuideStarCandidate].some)
                              else Pot.error(t),
                            Pot(_)
                          )
      catalogCands      = catalogPot.toOption.flatten
      // An observation target selection needs no lookup.
      extraStarId       = catalogCands
                            .filter(_ => canSearch)
                            .flatMap: cands =>
                              obsConf.remoteGSSelection.filter: selection =>
                                selection.catalogName.isDefined &&
                                  !cands.exists(c => selection.selects(c.id))
      extraStar        <- useEffectResultWithDeps(extraStarId): selection =>
                            selection
                              .flatMap(_.gaiaSourceId)
                              .fold(none[GuideStarCandidate].asRight[String].pure[IO]): id =>
                                (obsConf.agsState.foldMap(_.async.set(AgsState.LoadingCandidates)) *>
                                  CatalogClient[IO]
                                    .requestSingle(CatalogMessage.GSByIdRequest(id))
                                    .map(_.getOrElse(s"No answer looking up guide star $id".asLeft))
                                    .handleError(_.getMessage.asLeft))
                                  .guarantee(obsConf.agsState.foldMap(_.async.set(AgsState.Idle)))
                              .tupleLeft(selection)
      // The answer for the current selection. A failed lookup adds nothing, so AGS still runs.
      extraLookup       = extraStarId.flatMap: selection =>
                            extraStar.value.toOption.collect:
                              case (s, lookup) if s.contains(selection) => lookup
      allCands          = catalogCands
                            .flatMap: cands =>
                              extraStarId.fold(cands.some): _ =>
                                extraLookup.map(lookup => cands ++ lookup.toOption.flatten.toList)
                            .map(_ ++ obsTargetCands)
      agsCalcProps     <- useMemo(
                            (obsTargets.map(_.focus.id),
                             obsTime,
                             obsConf.constraints,
                             obsConf.agsWavelength,
                             obsConf.configuration,
                             obsConf.obsModeType,
                             obsConf.guidedAcqOffsets,
                             obsConf.guidedSciOffsets,
                             allCands,
                             obsConf.guideProbe,
                             obsConf.altairMode
                            )
                          ):
                            case (Some(focusedId),
                                  Some(obsTime),
                                  Some(constraints),
                                  Some(agsWavelength),
                                  observingMode,
                                  Some(obsModeType),
                                  acqOffsets,
                                  sciOffsets,
                                  Some(cands),
                                  guideProbe,
                                  altairMode
                                ) =>
                              AgsCalcProps(
                                focusedId,
                                obsTime,
                                constraints,
                                agsWavelength,
                                observingMode,
                                obsModeType,
                                acqOffsets,
                                sciOffsets,
                                cands,
                                obsTargetCount,
                                guideProbe,
                                altairMode
                              ).some
                            case _ => none
      anglesToTest      = obsConf.anglesToTest
      // The guide star is picked for a set of PAs. When they change (e.g. a new observation time
      // moves the average PA) the selection must be redone. The first computed value is skipped
      // so the selection loaded from the ODB is kept.
      prevAnglesToTest <- useRef(none[NonEmptyList[Angle]])
      _                <- useEffectWithDeps(anglesToTest): angles =>
                            val changed =
                              (prevAnglesToTest.value, angles).mapN(_ =!= _).exists(identity)
                            prevAnglesToTest.set(angles.orElse(prevAnglesToTest.value)) >>
                              guideStarSelection
                                .mod(_.resetKeepingSelection)
                                .when_(changed && obsConf.needGuideStar)
      // Debounced twin of `anglesToTest` for AGS consumption. We push the live value in on every
      // (structural) change, the debounced output lags by `AgsDebounceDelay`
      anglesDebounce   <- useDebounce(anglesToTest, AgsDebounceDelay.toMillis.toInt)
      _                <- useEffectWithDeps(anglesToTest): v =>
                            anglesDebounce.set(v)
      // request AGS calculation (on the debounced angles, see `anglesDebounce`)
      results          <- useAgsCalculation(
                            positions.coords.toOption.flatMap(_.toOption),
                            agsCalcProps.value,
                            anglesDebounce.debouncedValue,
                            obsConf.posAngleConstraint.isDefined,
                            obsConf.agsState,
                            guideStarSelection,
                            obsConf.needGuideStar,
                            workerClients
                          )
      // In case the selection changes remotely
      _                <- useEffectWithDeps((obsConf.remoteGSSelection, results.constrained)):
                            (selection, resultsPot) =>
                              resultsPot.toOption.foldMap: results =>
                                guideStarSelection.set(results.select(selection, obsTargetCount))
      // Reported only once AGS and the lookup have settled, so a pick is not flagged while it is
      // being checked. A star that was looked up but not found can't be among the AGS results, so
      // that doesn't wait for them: with no candidates at all, AGS doesn't run.
      manualGuideStar   =
        obsConf.remoteGSSelection
          .filter(_ => obsConf.agsState.forall(_.get.isIdle))
          .flatMap: selection =>
            extraLookup match
              case Some(Left(_))     => ManualGuideStar.LookupFailed.some
              case Some(Right(None)) => ManualGuideStar.NotFound.some
              case _                 =>
                results.constrained.toOption.map: usable =>
                  // As in the ODB, only ambiguous when there are observation targets to guide on.
                  if obsTargetCands.nonEmpty && selection.isAmbiguousWith(obsTargetCount)
                  then ManualGuideStar.Ambiguous
                  else if usable.exists(a => selection.selects(a.target.id))
                  then ManualGuideStar.Selected
                  else ManualGuideStar.Unusable
    yield AgsData(catalogPot, results, manualGuideStar, catalogFailed)
