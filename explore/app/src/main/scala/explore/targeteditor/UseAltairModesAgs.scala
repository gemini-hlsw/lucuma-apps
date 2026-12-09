// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.targeteditor

import boopickle.DefaultBasic.*
import cats.data.NonEmptyList
import cats.effect.IO
import cats.syntax.all.*
import crystal.Pot
import crystal.react.hooks.*
import explore.events.*
import explore.model.*
import explore.model.WorkerClients.*
import explore.model.boopickle.*
import explore.model.boopickle.CatalogPicklers.given
import explore.model.reusability.given
import explore.model.syntax.all.*
import explore.modes.AltairModeRows
import japgolly.scalajs.react.*
import lucuma.ags.*
import lucuma.core.enums.AltairMode
import lucuma.core.enums.GnirsCamera
import lucuma.core.enums.GnirsFilter
import lucuma.core.enums.GnirsFpuSlit
import lucuma.core.enums.GnirsGrating
import lucuma.core.enums.GnirsPrism
import lucuma.core.enums.GuideProbe
import lucuma.core.enums.PortDisposition
import lucuma.core.enums.Site
import lucuma.core.math.Angle
import lucuma.core.math.Coordinates
import lucuma.core.math.Wavelength
import lucuma.core.model.ConstraintSet
import lucuma.core.model.Target
import lucuma.core.model.Tracking
import lucuma.core.model.sequence.gnirs.GnirsFpu
import lucuma.itc.AltairParameters
import lucuma.odb.data.AltairConfiguration
import lucuma.react.primereact.hooks.useDebounce
import lucuma.schemas.model.BasicConfiguration
import lucuma.schemas.model.CentralWavelength
import lucuma.schemas.model.syntax.minimizeEphemeris
import lucuma.ui.reusability.given
import lucuma.ui.visualization.agsParams
import org.typelevel.log4cats.Logger
import workers.WorkerClient

import java.time.Instant
import scala.concurrent.duration.*

object UseAltairModesAgs:
  private val AgsDebounceDelay: FiniteDuration = 500.millis

  // The Altair WFS patrol field does not depend on the GNIRS slit, prism, grating or camera; only
  // the wavelength matters, through the R limits. So any GNIRS long slit setup will do.
  private def representativeGnirs(wavelength: Wavelength): BasicConfiguration =
    BasicConfiguration.GnirsSpectroscopy(
      GnirsFilter.Order4,
      GnirsFpu.Spectroscopy.Slit(GnirsFpuSlit.LongSlit_0_30),
      GnirsPrism.Mirror,
      GnirsGrating.D32,
      GnirsCamera.ShortBlue,
      CentralWavelength(wavelength)
    )

  // The requirements may not have a wavelength yet; the H band is the typical Altair use.
  private val FallbackWavelength: Wavelength = GnirsFilter.Order4.centralWavelength

  private def altairParameters(
    targetId:    Target.Id,
    obsTime:     Instant,
    constraints: ConstraintSet,
    baseCoords:  Coordinates,
    obsCoords:   ObservationTargetsCoordinatesAt,
    wavelength:  Option[Wavelength],
    angles:      NonEmptyList[Angle],
    candidates:  List[GuideStarCandidate],
    obsTargets:  Option[ObservationTargets],
    agsClient:   WorkerClient[IO, AgsMessage.Request]
  )(using Logger[IO]): IO[Map[AltairMode, AltairParameters]] =
    val configuration = representativeGnirs(wavelength.getOrElse(FallbackWavelength))

    AltairModeRows.GuideStarAltairModes
      .traverseFilter: mode =>
        // Behind Altair the science targets are candidates too; they are not cached with the catalog.
        val modeCandidates: List[GuideStarCandidate] =
          candidates ++
            ObservationGuideStars.candidatesFor(mode.guideProbe.some,
                                                obsTargets,
                                                obsCoords.forTarget
            )

        configuration
          .agsParams(PortDisposition.Side, mode.guideProbe.some, mode.some)
          .filter(_ => modeCandidates.nonEmpty)
          .flatTraverse: params =>
            agsClient
              .requestSingle:
                AgsMessage.AgsRequest(
                  targetId,
                  obsTime,
                  constraints,
                  configuration.agsWavelength,
                  baseCoords,
                  // For AGS sky coordinates behave like science coords.
                  obsCoords.scienceCoords ++ obsCoords.skyCoords,
                  obsCoords.blindOffsetCoords,
                  angles,
                  none,
                  none,
                  params,
                  modeCandidates
                )
              .map:
                _.flatMap(_.usable.headOption).flatMap: usable =>
                  AltairControls
                    .guideStarSeparation(baseCoords.some, usable.target.some, obsTime)
                    .flatMap:
                      AltairConfiguration.default(mode).itcParameters(_, usable.target.rBrightness)
          .map(_.tupleLeft(mode))
      .map(_.toMap)
      .handleErrorWith: t =>
        Logger[IO]
          .error(t)(s"Error on Altair modes ags calculation ${t.getMessage()}")
          .as(Map.empty)

  /**
   * The Altair parameters of the guide star AGS finds for each guide star Altair mode of the modes
   * table, pending while the search runs. A mode is missing while AGS runs or when no usable star
   * is found, so that its rows are not offered. Unlike `useAgs`, this is silent: it does not touch
   * the AGS state or the guide star selection.
   */
  def useAltairModesAgs(
    obsTargets:             Option[ObservationTargets],
    obsTime:                Option[Instant],
    positions:              ObsPositions,
    obsConf:                ObsConfiguration,
    requirementsWavelength: Option[Wavelength],
    agsClient:              WorkerClient[IO, AgsMessage.Request]
  )(using
    WorkerClient[IO, CatalogMessage.Request],
    Logger[IO]
  ): HookResult[Pot[Map[AltairMode, AltairParameters]]] =
    val obsCoords: Option[ObservationTargetsCoordinatesAt] =
      positions.coords.toOption.flatMap(_.toOption)

    // GNIRS rows are only offered where GN is preferred, so only there are Altair rows needed. The
    // search also runs while a mode exists, so its rows are already there when the mode is reverted.
    val enabled: Boolean =
      obsConf.needGuideStar &&
        obsConf.constraints.isDefined &&
        obsCoords.flatMap(_.baseCoords).exists(c => Site.GN.inPreferredDeclination(c.dec))

    for
      candidates     <-
        useEffectResultWithDeps(
          (obsTime.map(SiderealDiscretizedObsTime(_, obsConf.posAngleConstraint)),
           positions.baseTracking,
           obsConf.explicitBase,
           enabled
          )
        ): (discretizedObsTime, oTracking, explicitBase, enabled) =>
          // Prefer the explicit base override as the catalog search center
          val searchTracking: Option[Tracking] =
            explicitBase.map(Tracking.constant).orElse(oTracking)

          (discretizedObsTime, searchTracking)
            .mapN: (discretizedObsTime, baseTracking) =>
              CatalogClient[IO]
                .requestSingle:
                  CatalogMessage.GSRequest(
                    baseTracking.minimizeEphemeris(discretizedObsTime.obsTime),
                    discretizedObsTime.obsTime,
                    GuideProbe.AltairAOWFS
                  )
            .filter(_ => enabled)
            .getOrElse(none.pure[IO])
      hasTargetCands  = obsCoords.exists: coords =>
                          ObservationGuideStars
                            .candidatesFor(GuideProbe.AltairAOWFS.some, obsTargets, coords.forTarget)
                            .nonEmpty
      // A failed catalog search still leaves the observation targets to guide on.
      catalogPot      = candidates.value.value.fold(
                          Pot.pending,
                          t =>
                            if hasTargetCands then Pot(List.empty[GuideStarCandidate].some)
                            else Pot.error(t),
                          Pot(_)
                        )
      anglesDebounce <- useDebounce(obsConf.anglesToTest, AgsDebounceDelay.toMillis.toInt)
      _              <- useEffectWithDeps(obsConf.anglesToTest): v =>
                          anglesDebounce.set(v)
      parameters     <-
        useEffectResultWithDeps(
          (obsTargets.map(_.focus.id),
           obsTime,
           obsConf.constraints,
           obsCoords,
           requirementsWavelength,
           anglesDebounce.debouncedValue,
           catalogPot.toOption.flatten,
           enabled,
           obsTargets
          )
        ):
          case (Some(targetId),
                Some(obsTime),
                Some(constraints),
                Some(obsCoords),
                wavelength,
                angles,
                Some(candidates),
                true,
                obsTargets
              ) =>
            obsCoords.baseCoords.fold(Map.empty.pure[IO]): baseCoords =>
              altairParameters(
                targetId,
                obsTime,
                constraints,
                baseCoords,
                obsCoords,
                wavelength,
                angles.getOrElse(UnconstrainedAngles),
                candidates,
                obsTargets,
                agsClient
              )
          case _ =>
            Map.empty.pure[IO]
    // Pending while either search runs: the parameters keep their last value until the candidates
    // arrive, so they cannot tell on their own.
    yield if enabled then catalogPot >> parameters.value.value else Pot(Map.empty)
