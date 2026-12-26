// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.targeteditor

import cats.Order.given
import cats.data.NonEmptyList
import cats.effect.IO
import cats.syntax.all.*
import clue.FetchClient
import crystal.*
import crystal.react.*
import crystal.react.hooks.*
import crystal.react.reuse.*
import eu.timepit.refined.*
import eu.timepit.refined.auto.*
import explore.Icons
import explore.common.UserPreferencesQueries.AsterismPreferences
import explore.common.UserPreferencesQueries.GlobalUserPreferences
import explore.components.ui.ExploreStyles
import explore.model.*
import explore.model.InteractiveRegion
import explore.model.enums.AgsState
import explore.model.enums.Visible
import explore.optics.ModelOptics
import fs2.concurrent.SignallingRef
import japgolly.scalajs.react.*
import japgolly.scalajs.react.vdom.html_<^.*
import lucuma.core.math.Angle
import lucuma.core.math.Coordinates
import lucuma.core.math.Offset
import lucuma.core.model.Target
import lucuma.core.model.User
import lucuma.react.common.*
import lucuma.react.primereact.Button
import lucuma.react.primereact.Message
import lucuma.react.primereact.hooks.all.*
import lucuma.schemas.model.SlotId
import lucuma.ui.aladin.AladinFullScreen as UIFullScreen
import lucuma.ui.aladin.AladinFullScreenControl
import lucuma.ui.aladin.Fov
import lucuma.ui.aladin.ImageSurvey
import lucuma.ui.reusability.given
import lucuma.ui.syntax.all.*
import lucuma.ui.syntax.all.given
import monocle.Iso
import monocle.Lens
import org.typelevel.log4cats.Logger
import queries.schemas.UserPreferencesDB

import java.time.Instant
import scala.collection.immutable.SortedMap
import scala.collection.immutable.SortedSet

case class AladinCell(
  uid:                 User.Id,
  obsTargets:          ObservationTargets,
  obsTime:             Instant,
  obsConf:             Option[ObsConfiguration],
  positions:           ObsPositions,
  ags:                 AgsData,
  fullScreen:          View[AladinFullScreen],
  userPreferences:     View[UserPreferences],
  guideStarSelection:  View[GuideStarSelection],
  blindOffsetInfo:     Option[(Observation.Id, View[BlindOffset])],
  allTargets:          View[TargetList], // for blind offset, no undo
  assignSky:           Option[(SlotId, Coordinates) => IO[Unit]],
  addSkySlot:          Option[SlotId],
  resetSky:            Option[SlotId => IO[Unit]],
  isStaffOrAdmin:      Boolean,
  blindOffsetReadonly: Boolean,
  guiding:             Option[View[GuidingConfiguration]] = none,
  revertGuideStar:     Callback = Callback.empty,
  guideStarReadonly:   Boolean = true
) extends ReactFnProps(AladinCell.component):
  val needsAGS: Boolean =
    obsConf.exists(_.needGuideStar)

  val anglesToTest: Option[NonEmptyList[Angle]] =
    obsConf.flatMap(_.anglesToTest)

  val targetNotObservable: Boolean =
    obsConf.exists(_.targetNotObservable)

  def durationAvailable: Boolean =
    obsConf.flatMap(_.obsDuration).isDefined

  def modeSelected: Boolean =
    obsConf.exists(_.configuration.isDefined)

end AladinCell

trait AladinCommon:
  given Reusability[AgsState] = Reusability.byEq

  def userPrefsSetter(
    uid:                User.Id,
    showCatalog:        Option[Visible] = None,
    agsOverlay:         Option[Visible] = None,
    fullScreen:         Option[AladinFullScreen] = None,
    scienceOffsets:     Option[Visible] = None,
    acquisitionOffsets: Option[Visible] = None
  )(using Logger[IO], FetchClient[IO, UserPreferencesDB]): Callback =
    GlobalUserPreferences
      .storeAladinPreferences[IO](
        uid,
        showCatalog = showCatalog,
        agsOverlay = agsOverlay,
        scienceOffsets = scienceOffsets,
        acquisitionOffsets = acquisitionOffsets,
        fullScreen = fullScreen
      )
      .runAsync
      .void

object AladinCell extends ModelOptics with AladinCommon:
  import GuideStarSelection.*

  private type Props = AladinCell

  private val fovLens: Lens[AsterismVisualOptions, Fov] =
    Lens[AsterismVisualOptions, Fov](t => Fov(t.fovRA, t.fovDec)): f =>
      t => t.copy(fovRA = f.x, fovDec = f.y)

  val fullScreenIso: Iso[AladinFullScreen, UIFullScreen] =
    Iso[AladinFullScreen, UIFullScreen](x => UIFullScreen(x.value))(x => AladinFullScreen(x.value))

  // Only the horizontal fov is restored. Changes under 10 arcsec are not worth saving
  private def fovChanged(a: AsterismVisualOptions, b: AsterismVisualOptions): Boolean =
    (a.fovRA.toMicroarcseconds - b.fovRA.toMicroarcseconds).abs >= 1e7

  // Changes under 1 arcsec are not worth saving
  private def offsetChanged(a: AsterismVisualOptions, b: AsterismVisualOptions): Boolean =
    val diffP = b.viewOffset.p.toAngle.difference(a.viewOffset.p.toAngle)
    val diffQ = b.viewOffset.q.toAngle.difference(a.viewOffset.q.toAngle)
    diffP.toMicroarcseconds >= 1e6 || diffQ.toMicroarcseconds >= 1e6

  /**
   * Sets and saves the visual options. Aladin holds on to the handlers it is given, so the current
   * options are read through `modCB` rather than from a stale closure. The options are saved whole,
   * or a row inserted before its id is known would be left partial. The preferences cache holds
   * what was last saved.
   */
  private class OptionsSaver(
    uid:             User.Id,
    targetIds:       NonEmptyList[Target.Id],
    options:         View[Pot[AsterismVisualOptions]],
    userPreferences: View[UserPreferences],
    currentIds:      CallbackTo[NonEmptyList[Target.Id]]
  )(using Logger[IO], FetchClient[IO, UserPreferencesDB]):
    private val ready: ViewOpt[AsterismVisualOptions] =
      options.zoom(Pot.readyPrism[AsterismVisualOptions])

    private val cached: View[Option[AsterismVisualOptions]] =
      userPreferences.zoom:
        UserPreferences.asterismVisualOptions(UserPreferences.AsterismKey.fromTargetIds(targetIds))

    // Replies can come out of order, the newest row is the one loaded
    private val newestId: Int => AsterismVisualOptions => AsterismVisualOptions =
      id => AsterismVisualOptions.id.modify(_.fold(id)(_.max(id)).some)

    // The reply can arrive after a change of asterism, the options are no longer ours then
    private def storeId(id: Int): Callback =
      currentIds.flatMap(ids => ready.mod(newestId(id)).when_(ids === targetIds)) *>
        cached.mod(_.map(newestId(id)))

    private def persist(o: AsterismVisualOptions): Callback =
      AsterismPreferences
        .updateAladinPreferences[IO](
          o.id,
          uid,
          targetIds,
          o.fovRA.some,
          o.fovDec.some,
          o.saturation.value.some,
          o.brightness.value.some,
          o.viewOffset.some,
          (o.imageSurvey, o.imageSurveyDefault).some
        )
        .flatMap(_.traverse_(id => storeId(id).to[IO]))
        .runAsync

    def mod(
      f:       AsterismVisualOptions => AsterismVisualOptions,
      changed: (AsterismVisualOptions, AsterismVisualOptions) => Boolean
    ): Callback =
      ready.modCB(
        f,
        (_, cur) =>
          cur.foldMap: o =>
            cached.modCB(
              c => if changed(c.getOrElse(AsterismVisualOptions.Default), o) then o.some else c,
              (prev, now) => persist(o).unless_(prev === now)
            )
      )

    // Always store the offset when centering
    val offsetOnCenter: ViewOpt[Offset] =
      ready
        .withOnMod(_.foldMap(o => cached.set(o.some) *> persist(o)))
        .zoom(AsterismVisualOptions.viewOffset)

  private val component = ScalaFnComponent[Props]: props =>
    for {
      _              <- useGivenContext(AppContext)
      // Pending sky-position changes for optimistic updates, keyed by slot:
      optimisticSky  <- useStateView(SortedMap.empty[SlotId, Option[Coordinates]])
      // set of slots we currently have a position for.
      realSlots       = props.positions.coords.toOption
                          .flatMap(_.toOption)
                          .fold(SortedSet.empty[SlotId])(c => SortedSet.from(c.slotCoords.keys))
      // reconcile local state with the remote values for slot assignments
      _              <- useEffectWithDeps((optimisticSky.get, realSlots)): (pending, real) =>
                          def settled(slot: SlotId, expected: Option[Coordinates]): Boolean =
                            expected.fold(!real.contains(slot))(_ => real.contains(slot))
                          val reconciled                                                    = pending.toList.collect:
                            case (slot, expected) if settled(slot, expected) => slot
                          optimisticSky.mod(_ -- reconciled).whenA(reconciled.nonEmpty)
      // Reference to root
      root           <- useMemo(())(_ => domRoot)
      // target options, will be read from the user preferences cache
      options        <- useStateView(
                          props.userPreferences.get.asterismPreferences
                            .get(UserPreferences.AsterismKey.fromTargetIds(props.obsTargets.ids))
                            .fold(pending[AsterismVisualOptions])(_.ready)
                        )
      _              <- useEffectWithDeps((props.uid, props.obsTargets.ids)): (uid, tids) =>
                          val key = UserPreferences.AsterismKey.fromTargetIds(tids)

                          def applyOptions(o: AsterismVisualOptions): Callback =
                            options.set(o.ready) *>
                              setVariable(root, "saturation", o.saturation) *>
                              setVariable(root, "brightness", o.brightness)

                          props.userPreferences.get.asterismPreferences.get(key) match
                            case Some(o) =>
                              applyOptions(o)
                            case None    =>
                              options.set(pending[AsterismVisualOptions]) *>
                                AsterismPreferences
                                  .queryAsterism[IO](uid, tids)
                                  .runAsyncAndThen:
                                    case Right(Some(o)) =>
                                      // try to read it from the db and send to cache
                                      props.userPreferences
                                        .zoom(UserPreferences.asterismVisualOptions(key))
                                        .set(o.some) *> applyOptions(o)
                                    case _              =>
                                      // if not found in db, use default and send to cache
                                      applyOptions(AsterismVisualOptions.Default)
      // Hold the mouse position on a SignallingRef instead of react state to avoid a re-rending loop.
      mouseSignal    <- useEffectResultOnMount(SignallingRef.of[IO, Option[Coordinates]](none))
      setMouseCoords <- useCallbackWithDeps(mouseSignal.value.value.toOption.isDefined): _ =>
                          (coords: Option[Coordinates]) =>
                            mouseSignal.value.value.toOption.foldMap(_.set(coords).runAsync)
      _              <- useEffectWithDeps(
                          (props.positions.coords.toOption
                             .flatMap(_.toOption)
                             .flatMap(_.baseOrBlindCoords),
                           mouseSignal.value.value.toOption.isDefined
                          )
                        ): (coords, _) =>
                          setMouseCoords.value(coords)
      // Aladin keeps the handlers it was created with, they read the current targets from here
      targetIds      <- useRef(props.obsTargets.ids)
      _              <- useEffectWithDeps(props.obsTargets.ids)(targetIds.set)
      menuRef        <- usePopupMenuRef
      // throwaway: compare the canvas renderer with the SVG one
      useCanvas      <- useStateView(true)
    } yield
      val globalPreferences = props.userPreferences.zoom(UserPreferences.globalPreferences)

      val fullScreenView =
        globalPreferences
          .zoom(GlobalPreferences.fullScreen)
          .withOnMod: v =>
            props.fullScreen.set(v) *> userPrefsSetter(props.uid, fullScreen = v.some)

      val coordinatesSetter =
        setMouseCoords.map(set => (c: Coordinates) => set(c.some))

      def saver(ids: NonEmptyList[Target.Id]): OptionsSaver =
        OptionsSaver(props.uid, ids, options, props.userPreferences, targetIds.get)

      val fovSetter =
        (newFov: Fov) => targetIds.get.flatMap(saver(_).mod(fovLens.replace(newFov), fovChanged))

      val offsetChangeInAladin = (newOffset: Offset) =>
        targetIds.get.flatMap:
          saver(_).mod(AsterismVisualOptions.viewOffset.replace(newOffset), offsetChanged)

      val offsetOnCenter = saver(props.obsTargets.ids).offsetOnCenter

      val surveySetter = (chosen: ImageSurvey, default: ImageSurvey) =>
        targetIds.get.flatMap:
          saver(_).mod(_.withSurvey(chosen, default), AsterismVisualOptions.surveyChanged)

      val guideStar = props.guideStarSelection.get.analysis

      val agsResults     = props.ags.results
      val agsResultsList = agsResults.constrained.toOption.getOrElse(List.empty)

      // Apply the optimistic sky changes.
      def mergedCoords(
        obsCoords: ObservationTargetsCoordinatesAt
      ): ObservationTargetsCoordinatesAt =
        optimisticSky.get.foldLeft(obsCoords): (acc, entry) =>
          val (slot, oc) = entry
          oc match
            case Some(c) =>
              if acc.slotCoords.contains(slot) then acc
              else acc.copy(slots = acc.slots.updated(slot, SlotInfo(c, None)))
            case None    =>
              acc.copy(slots = acc.slots.removed(slot))

      def renderAladin(
        opts:        AsterismVisualOptions,
        trackingMap: RegionOrTrackingMap,
        realCoords:  ObservationTargetsCoordinatesAt // subscription coords
      ): VdomNode =
        val assignSkyOptimistic: Option[(SlotId, Coordinates) => IO[Unit]] =
          props.assignSky.map: assign =>
            (slot, c) =>
              optimisticSky.mod(_.updated(slot, c.some)).to[IO] *>
                assign(slot, c).onError { case _ => optimisticSky.mod(_.removed(slot)).to[IO] }

        // Slots whose assignment is still in flight
        val pendingSlots: Set[SlotId] = optimisticSky.get.keySet

        val mergedForMarker: ObservationTargetsCoordinatesAt = mergedCoords(realCoords)

        // Build clickable regions for the aladin component, in practice the only one so far is ghost ifu2 sky.
        val interactiveRegions: List[InteractiveRegion] =
          InteractiveRegion.forViz(
            props.obsConf.flatMap(ConfigurationForVisualization.fromObsConfiguration),
            mergedForMarker,
            props.allTargets.get.get(_).exists(_.isTargetOfOpportunity),
            guideStar,
            assignSkyOptimistic
          )

        // While the Base Position is armed, any click in the field sets it.
        val clickAnywhere: Option[Coordinates => IO[Unit]] =
          props.assignSky.flatMap: assign =>
            Option.when(props.addSkySlot.contains(SlotId.Base)): (c: Coordinates) =>
              assign(SlotId.Base, c)
        AladinContainer(
          props.obsTargets,
          props.obsTime,
          props.obsConf.flatMap(_.obsDuration),
          trackingMap,
          mergedForMarker,
          props.obsConf.flatMap(ConfigurationForVisualization.fromObsConfiguration),
          globalPreferences.get,
          opts,
          coordinatesSetter,
          mouseSignal.value.value.toOption,
          interactiveRegions,
          clickAnywhere,
          pendingSlots,
          fovSetter,
          offsetChangeInAladin.reuseAlways,
          surveySetter,
          guideStar,
          agsResults,
          props.anglesToTest,
          props.obsConf.flatMap(_.agsState).map(_.get),
          props.isStaffOrAdmin,
          baseExplicit = props.obsConf.flatMap(_.explicitBase).isDefined,
          useCanvas = useCanvas.get
        )

      val renderToolbar: (AsterismVisualOptions) => VdomNode =
        (t: AsterismVisualOptions) =>
          val agsState = props.obsConf
            .flatMap(_.agsState.map(_.get))
            .getOrElse(AgsState.Idle)
          mouseSignal.value.value.toOption.map: signal =>
            AladinToolbar(
              Fov(t.fovRA, t.fovDec),
              signal,
              agsState,
              guideStar,
              ObservationGuideStars.names(props.obsTargets),
              globalPreferences.get.agsOverlay,
              offsetOnCenter
            )

      // Only meaningful once a mode is chosen, since the allowed probes depend on it.
      val renderGuideProbeControl: VdomNode =
        (props.obsConf.flatMap(_.obsModeType), props.guiding).mapN: (modeType, view) =>
          GuideProbeControl(
            modeType,
            props.obsConf.exists(_.nodAndShuffle),
            props.obsConf.flatMap(_.defaultGuideProbe),
            view,
            props.blindOffsetReadonly
          )

      val renderAgsOverlay: AsterismVisualOptions => VdomNode =
        (_: AsterismVisualOptions) =>
          if (props.needsAGS && globalPreferences.get.agsOverlay)
            props.obsConf
              .flatMap(_.agsState)
              .map: agsState =>
                <.div(
                  ExploreStyles.AgsOverlay |+| ExploreStyles.VisualizationStale
                    .when_(agsState.get === AgsState.Calculating),
                  AgsOverlay(
                    props.guideStarSelection,
                    agsResultsList.filter(_.isUsable),
                    agsState.get,
                    props.modeSelected,
                    props.durationAvailable,
                    props.ags.candidates.isReady,
                    props.anglesToTest.isDefined,
                    props.targetNotObservable,
                    props.ags.manualGuideStar,
                    props.ags.catalogFailed,
                    props.obsConf.flatMap(_.remoteGSSelection),
                    ObservationGuideStars.names(props.obsTargets),
                    props.guideStarReadonly,
                    props.revertGuideStar
                  )
                )
          else EmptyVdom

      val renderAddPositionOverlay: VdomNode =
        // Banner for the shared "click to place" mode.
        props.addSkySlot match
          case Some(SlotId.Base)                    =>
            <.div(ExploreStyles.AddPositionOverlay,
                  "Click anywhere to set the Base Position (Esc to cancel)"
            )
          case Some(_) if props.assignSky.isDefined =>
            <.div(ExploreStyles.AddPositionOverlay,
                  "Click in the shaded area to set the sky position (Esc to cancel)"
            )
          case _                                    =>
            EmptyVdom

      val renderBlindOffsetControl =
        (props.positions.baseTracking, props.blindOffsetInfo).mapN: (bt, boInfo) =>
          BlindOffsetControl(
            boInfo._1,
            boInfo._2,
            props.obsTime,
            bt,
            props.obsConf.flatMap(_.configuration).flatMap(_.instrument),
            props.obsTargets,
            props.allTargets,
            props.blindOffsetReadonly
          )

      <.div(ExploreStyles.TargetAladinCell)(
        (props.positions.trackingMap, props.positions.coords).tupled.renderPot: (etr, eco) =>
          (etr, eco).tupled.fold(
            err => Message(severity = Message.Severity.Error, text = err),
            (tr, co) =>
              React.Fragment(
                <.div(
                  ExploreStyles.AladinContainerColumn,
                  <.div(
                    ExploreStyles.AladinTopRightControls,
                    renderGuideProbeControl,
                    AladinFullScreenControl(fullScreenView.zoom(fullScreenIso))
                  ),
                  <.div(
                    ExploreStyles.AladinToolbox,
                    Button(onClickE = menuRef.toggle).withMods(
                      ExploreStyles.ButtonOnAladin,
                      Icons.ThinSliders
                    )
                  ),
                  options.get.renderPot(opt =>
                    React.Fragment(renderAladin(opt, tr, co),
                                   renderToolbar(opt),
                                   renderAgsOverlay(opt),
                                   renderAddPositionOverlay
                    )
                  )
                ),
                renderBlindOffsetControl
              )
          ),
        options
          .zoom(Pot.readyPrism[AsterismVisualOptions])
          .mapValue: options =>
            AladinPreferencesMenu(
              props.uid,
              props.obsTargets.ids,
              globalPreferences,
              options,
              menuRef,
              props.isStaffOrAdmin,
              useCanvas
            )
      )
