// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.targeteditor

import cats.Order.*
import cats.data.NonEmptyList
import cats.syntax.all.*
import explore.components.ui.ExploreStyles
import explore.model.AGSVisibility
import explore.model.ConfigurationForVisualization
import explore.model.GhostSkySlot
import explore.model.MaskDesign
import explore.model.MaskDesignSlit
import explore.model.enums.AgsState
import explore.model.reusability.given
import japgolly.scalajs.react.*
import japgolly.scalajs.react.Reusability.*
import lucuma.ags.Ags
import lucuma.ags.AgsAnalysis
import lucuma.ags.AgsVisualization
import lucuma.ags.DebugShape
import lucuma.ags.PatrolFieldVisualization
import lucuma.core.enums.DaytimeCalibrationObservingModeType
import lucuma.core.enums.ExchangeObservingModeType
import lucuma.core.enums.Flamingos2LyotWheel
import lucuma.core.enums.GuideProbe
import lucuma.core.enums.MosSlitPriority
import lucuma.core.enums.ObservingModeType
import lucuma.core.enums.PortDisposition
import lucuma.core.enums.VisitorObservingModeType
import lucuma.core.geom.ShapeExpression
import lucuma.core.geom.ShapeInterpreter
import lucuma.core.geom.ShapePolygon
import lucuma.core.geom.flamingos2
import lucuma.core.geom.ghost
import lucuma.core.geom.gmos
import lucuma.core.geom.mos.MosMaskGeometry
import lucuma.core.geom.offsets.GeometryType
import lucuma.core.geom.offsets.OffsetPosition
import lucuma.core.geom.offsets.OffsetPositions
import lucuma.core.geom.pwfs
import lucuma.core.geom.syntax.all.*
import lucuma.core.math.Angle
import lucuma.core.math.Coordinates
import lucuma.core.math.Offset
import lucuma.react.common.Css
import lucuma.schemas.model.SlotId
import lucuma.ui.reusability.given
import lucuma.ui.visualization.*

import scala.collection.immutable.SortedMap

private given Reusability[Map[SlotId, Coordinates]] = Reusability.map

// Hooks for shapes
def usePatrolFieldShapes(
  vizConf:                Option[ConfigurationForVisualization],
  selectedGS:             Option[AgsAnalysis.Usable],
  baseCoordinates:        Option[Coordinates],
  blindOffset:            Option[Coordinates],
  scienceOffsetsFromBase: List[Offset],
  pfVisibility:           AGSVisibility,
  anglesToTest:           Option[NonEmptyList[Angle]],
  agsState:               Option[AgsState]
)(using ShapeInterpreter): HookResult[Option[SortedMap[Css, ShapeExpression]]] =

  extension (geometryType: GeometryType)
    def css: Css = geometryType match
      case GeometryType.Base              => VisualizationStyles.PatrolFieldBase
      case GeometryType.BlindOffset       => VisualizationStyles.PatrolFieldBlindOffset
      case GeometryType.AcqGuidedOffset   => VisualizationStyles.PatrolFieldAcquisitionOffset
      case GeometryType.AcqUnguidedOffset => VisualizationStyles.PatrolFieldAcquisitionOffset
      case GeometryType.SciGuidedOffset   => VisualizationStyles.PatrolFieldScienceOffset
      case GeometryType.SciUnguidedOffset => VisualizationStyles.PatrolFieldScienceOffset
      case GeometryType.AgsIntersection   => VisualizationStyles.PatrolFieldIntersectionDebug
      case GeometryType.AgsVignetting     => VisualizationStyles.DebugScienceVignetting
      case GeometryType.NoZone            => VisualizationStyles.PatrolFieldNoZones

  val isVisible: Boolean =
    pfVisibility.showBase.value || pfVisibility.showBlindOffset.value ||
      pfVisibility.showAcquisitionOffset.value || pfVisibility.showScienceOffset.value ||
      pfVisibility.showIntersection.value || pfVisibility.showNoZones.value

  useMemo(
    (vizConf,
     selectedGS,
     baseCoordinates,
     blindOffset,
     scienceOffsetsFromBase,
     pfVisibility,
     anglesToTest,
     agsState
    )
  ) { (vizConf, selectedGS, baseCoordinates, blindOffset, scienceOffsetsFromBase, _, _, _) =>
    val fallbackPA = vizConf.map(_.posAngle).map(NonEmptyList.one)

    val allAngles =
      if (pfVisibility.showAllAngles.value)
        anglesToTest.orElse(fallbackPA)
      else
        selectedGS
          .flatMap(_.posAngle.some)
          .map(NonEmptyList.one)
          .orElse(fallbackPA)

    for
      conf       <- vizConf.map(_.configuration).filter(_ => isVisible)
      agsParams  <- conf.agsParams(
                      PortDisposition.Side,
                      vizConf.flatMap(_.guideProbe),
                      vizConf.flatMap(_.altairMode)
                    )
      baseCoords <- baseCoordinates
      paAngles   <- allAngles
    yield
      val positions: OffsetPositions =
        Ags.generatePositions(
          baseCoords.some,
          blindOffset,
          paAngles,
          vizConf.flatMap(_.asAcqOffsets),
          vizConf.flatMap(_.asSciOffsets)
        )

      val noZoneOffsets: List[OffsetPosition] =
        val sciOffsets   = scienceOffsetsFromBase
          .map(OffsetPosition(GeometryType.NoZone, _, Angle.Angle0))
        val blindOffsets = blindOffset
          .map(o => baseCoords.diff(o).offset)
          .map(o => OffsetPosition(GeometryType.NoZone, o, Angle.Angle0))
          .toList
        (sciOffsets ++ blindOffsets).distinct

      val visualizations: NonEmptyList[DebugShape] =
        AgsVisualization.patrolFieldGeometries(agsParams,
                                               positions.value.toNonEmptyList
        ) ++ AgsVisualization.noZoneShapes(agsParams, noZoneOffsets)

      val individualFields: List[(Css, ShapeExpression)] =
        visualizations.toList
          .filter: pfv =>
            pfv.position.geometryType match
              case GeometryType.Base              => pfVisibility.showBase.value
              case GeometryType.BlindOffset       => pfVisibility.showBlindOffset.value
              case GeometryType.AcqGuidedOffset   => pfVisibility.showAcquisitionOffset.value
              case GeometryType.AcqUnguidedOffset => pfVisibility.showAcquisitionOffset.value
              case GeometryType.SciGuidedOffset   => pfVisibility.showScienceOffset.value
              case GeometryType.SciUnguidedOffset => pfVisibility.showScienceOffset.value
              case GeometryType.AgsIntersection   => pfVisibility.showIntersection.value
              case GeometryType.NoZone            => pfVisibility.showNoZones.value
              case GeometryType.AgsVignetting     => false
          .zipWithIndex
          .map: (pfv, idx) =>
            val baseCss = pfv.position.geometryType.css
            val idxCss  = Css(s"pf-idx-$idx")
            (baseCss |+| idxCss, pfv.shape)

      val intersections: List[(Css, ShapeExpression)] =
        if (pfVisibility.showIntersection.value)
          visualizations.toList
            .groupBy(_.position.posAngle)
            .values
            .map:
              _.collectFirst:
                case PatrolFieldVisualization(_, _, i, _) =>
                  (VisualizationStyles.PatrolFieldIntersectionDebug, i)
            .toList
            .flattenOption
        else
          List.empty

      // We need a hidden achor centered at 0, 0
      val anchor: Option[ShapeExpression] =
        conf.obsModeType match
          case ObservingModeType.Flamingos2LongSlit                                      =>
            flamingos2.candidatesArea.candidatesArea(Flamingos2LyotWheel.F16).some
          case ObservingModeType.Flamingos2Imaging                                       =>
            flamingos2.candidatesArea.candidatesArea(Flamingos2LyotWheel.F16).some
          case ObservingModeType.Flamingos2Mos                                           =>
            flamingos2.candidatesArea.candidatesArea(Flamingos2LyotWheel.F16).some
          case ObservingModeType.GmosNorthLongSlit | ObservingModeType.GmosSouthLongSlit =>
            gmos.candidatesArea.candidatesArea.some
          case ObservingModeType.GmosNorthImaging | ObservingModeType.GmosSouthImaging   =>
            gmos.candidatesArea.candidatesArea.some
          case ObservingModeType.GmosNorthMos | ObservingModeType.GmosSouthMos           =>
            gmos.candidatesArea.candidatesArea.some
          case ObservingModeType.GmosNorthIfu | ObservingModeType.GmosSouthIfu           =>
            gmos.candidatesArea.candidatesArea.some
          case ObservingModeType.Igrins2LongSlit                                         =>
            pwfs.patrolField.patrolField.some
          case ObservingModeType.GhostIfu                                                =>
            ghost.scienceArea.fov.some
          case ObservingModeType.GnirsImaging | ObservingModeType.GnirsLongSlit |
              ObservingModeType.GnirsIfu =>
            // PWFS or, behind Altair, the AOWFS patrol field.
            agsParams.patrolFieldShape.some
          case ObservingModeType.ScorpioLongSlit | ObservingModeType.ScorpioImaging      =>
            pwfs.patrolField.patrolField.some
          case _: VisitorObservingModeType                                               =>
            pwfs.patrolField.patrolField.some
          case _: ExchangeObservingModeType | _: DaytimeCalibrationObservingModeType     =>
            none // We won't get this far for exchange or daytime observations, anyway

      SortedMap.from(
        anchor.map((VisualizationStyles.Anchor, _)).toList ++ (individualFields ++ intersections)
      )
  }.map(_.value)

// On-sky shapes for a mask, drawn at the observation position and PA
// The fitted geometry is in the design's own orientation, so it is turned from the
// design PA to the observation PA, the same way the instrument outline is rotated.
private def mosMaskShapes(
  design:   MaskDesign,
  posAngle: Angle
): Option[SortedMap[Css, ShapeExpression]] =
  MosMaskGeometry
    .fromSlits(
      design.instrument,
      design.dispersionDirection,
      design.pointing,
      design.slits.map: s =>
        MosMaskGeometry.Slit(
          coordinates = s.coordinates,
          x = s.x.toDouble,
          y = s.y.toDouble,
          width = s.width,
          length = s.length,
          offsetAlongSlit = s.offsetAlongSlit,
          offsetAcrossSlit = s.offsetAcrossSlit,
          tilt = s.tilt
        )
    )
    .map: geometry =>
      // The shapes are offsets from the design's pointing, drawn anchored at the base
      // coordinates
      val rotation: Angle = posAngle - design.positionAngle

      val paMismatch: Boolean = design.paMismatch(posAngle)

      val apertures: List[(MaskDesignSlit, ShapeExpression)] =
        design.slits
          .zip(geometry.slits.map(_ ⟲ rotation))
          .filter(_._1.priority =!= MosSlitPriority.Ignore)

      val slits: List[(Css, ShapeExpression)] =
        apertures.map: (s, shape) =>
          val css =
            if (s.isAcquisition) ExploreStyles.MosMaskAcquisitionBox
            else ExploreStyles.MosMaskSlit
          (css |+| Css(s"mos-mask-aperture-${s.id}"), shape)

      // The apertures are cut out of the plate, as in the physical mask.
      val body: ShapeExpression =
        apertures.foldLeft(geometry.outline ⟲ rotation)((b, aperture) => b - aperture._2)

      SortedMap.from(
        (ExploreStyles.MosMaskOutline |+| ExploreStyles.MosMaskPaMismatch.when_(paMismatch),
         body
        ) :: slits
      )

def useVisualizationShapes(
  vizConf:         Option[ConfigurationForVisualization],
  baseCoordinates: Option[Coordinates],
  slotCoords:      Map[SlotId, Coordinates],
  selectedSlot:    Option[SlotId],
  agsOverlay:      Boolean,
  selectedGS:      Option[AgsAnalysis.Usable],
  patrolField:     Option[List[ShapePolygon]]
): HookResult[Option[(Css, Option[SortedMap[Css, ShapeExpression]])]] =
  useMemo(
    (vizConf, baseCoordinates, slotCoords, selectedSlot, agsOverlay, selectedGS, patrolField)
  ) {
    (
      vizConf,
      baseCoordinates,
      slotCoords,
      selectedSlot,
      agsOverlay,
      selectedGS,
      patrolField
    ) =>
      val candidatesVisibilityCss: Css =
        ExploreStyles.GuideStarCandidateVisible.when_(agsOverlay)

      val patrolFieldIntersection: Option[ShapeExpression] =
        patrolField.map(ShapePolygon.toShapeExpression)

      (vizConf.map(_.configuration.obsModeType), baseCoordinates).flatMapN: (conf, baseCoords) =>
        val maskShapes: Option[SortedMap[Css, ShapeExpression]] =
          for
            design   <- vizConf.flatMap(_.maskDesign)
            posAngle <- selectedGS.map(_.posAngle).orElse(vizConf.map(_.posAngle))
            shapes   <- mosMaskShapes(design, posAngle)
          yield shapes

        // The fitted mask replaces the nominal slit placement area the instrument
        // geometry draws, so drop the latter when a design is available.
        extension (shapes: Option[SortedMap[Css, ShapeExpression]])
          def withMaskShapes: Option[SortedMap[Css, ShapeExpression]] =
            val nominalAreas =
              List(VisualizationStyles.GmosScienceCcd, VisualizationStyles.Flamingos2ScienceArea)
                .map(_.htmlClass)
            (shapes, maskShapes) match
              case (Some(s), Some(m)) =>
                (s.filterNot((css, _) => nominalAreas.exists(css.htmlClass.contains)) ++ m).some
              case (s, m)             => s.orElse(m)

        conf match
          case ObservingModeType.Flamingos2LongSlit                                      =>
            val probeVisibilityCss = vizConf.flatMap(_.guideProbe) match
              case Some(GuideProbe.PWFS2) | Some(GuideProbe.PWFS1) =>
                VisualizationStyles.PwfsProbeArmVisible
              case _                                               =>
                VisualizationStyles.Flamingos2ProbeArmVisible

            (probeVisibilityCss,
             Flamingos2Geometry.f2Geometry(
               baseCoords,
               vizConf.map(_.posAngle),
               vizConf.map(_.configuration),
               PortDisposition.Side,
               vizConf.flatMap(_.guideProbe),
               selectedGS,
               patrolFieldIntersection,
               candidatesVisibilityCss
             )
            ).some
          case ObservingModeType.Flamingos2Imaging                                       =>
            val probeVisibilityCss = vizConf.flatMap(_.guideProbe) match
              case Some(GuideProbe.PWFS2) | Some(GuideProbe.PWFS1) =>
                VisualizationStyles.PwfsProbeArmVisible
              case _                                               =>
                VisualizationStyles.Flamingos2ProbeArmVisible

            (probeVisibilityCss,
             Flamingos2Geometry.f2Geometry(
               baseCoords,
               vizConf.map(_.posAngle),
               vizConf.map(_.configuration),
               PortDisposition.Side,
               vizConf.flatMap(_.guideProbe),
               selectedGS,
               patrolFieldIntersection,
               candidatesVisibilityCss
             )
            ).some
          case ObservingModeType.Flamingos2Mos                                           =>
            val probeVisibilityCss = vizConf.flatMap(_.guideProbe) match
              case Some(GuideProbe.PWFS2) | Some(GuideProbe.PWFS1) =>
                VisualizationStyles.PwfsProbeArmVisible
              case _                                               =>
                VisualizationStyles.Flamingos2ProbeArmVisible

            (probeVisibilityCss,
             Flamingos2Geometry
               .f2Geometry(
                 baseCoords,
                 vizConf.map(_.posAngle),
                 vizConf.map(_.configuration),
                 PortDisposition.Side,
                 vizConf.flatMap(_.guideProbe),
                 selectedGS,
                 patrolFieldIntersection,
                 candidatesVisibilityCss
               )
               .withMaskShapes
            ).some
          case ObservingModeType.GmosNorthLongSlit | ObservingModeType.GmosSouthLongSlit =>
            val probeVisibilityCss = vizConf.flatMap(_.guideProbe) match
              case Some(GuideProbe.PWFS2) | Some(GuideProbe.PWFS1) =>
                VisualizationStyles.PwfsProbeArmVisible
              case _                                               =>
                Css.Empty

            (probeVisibilityCss,
             GmosGeometry.gmosGeometry(
               baseCoords,
               vizConf.map(_.posAngle),
               vizConf.map(_.configuration),
               PortDisposition.Side,
               vizConf.flatMap(_.guideProbe),
               selectedGS,
               patrolFieldIntersection,
               candidatesVisibilityCss
             )
            ).some
          case ObservingModeType.GmosNorthImaging | ObservingModeType.GmosSouthImaging   =>
            val probeVisibilityCss = vizConf.flatMap(_.guideProbe) match
              case Some(GuideProbe.PWFS2) | Some(GuideProbe.PWFS1) =>
                VisualizationStyles.GmosCcdVisible |+| VisualizationStyles.PwfsProbeArmVisible
              case _                                               =>
                VisualizationStyles.GmosCcdVisible

            (probeVisibilityCss,
             GmosGeometry.gmosGeometry(
               baseCoords,
               vizConf.map(_.posAngle),
               vizConf.map(_.configuration),
               PortDisposition.Side,
               vizConf.flatMap(_.guideProbe),
               selectedGS,
               patrolFieldIntersection,
               candidatesVisibilityCss
             )
            ).some
          case ObservingModeType.GmosNorthMos | ObservingModeType.GmosSouthMos           =>
            val probeVisibilityCss = vizConf.flatMap(_.guideProbe) match
              case Some(GuideProbe.PWFS2) | Some(GuideProbe.PWFS1) =>
                VisualizationStyles.GmosCcdVisible |+| VisualizationStyles.PwfsProbeArmVisible
              case _                                               =>
                VisualizationStyles.GmosCcdVisible

            (probeVisibilityCss,
             GmosGeometry
               .gmosGeometry(
                 baseCoords,
                 vizConf.map(_.posAngle),
                 vizConf.map(_.configuration),
                 PortDisposition.Side,
                 vizConf.flatMap(_.guideProbe),
                 selectedGS,
                 patrolFieldIntersection,
                 candidatesVisibilityCss
               )
               .withMaskShapes
            ).some
          case ObservingModeType.GmosNorthIfu | ObservingModeType.GmosSouthIfu           =>
            val probeVisibilityCss = vizConf.flatMap(_.guideProbe) match
              case Some(GuideProbe.PWFS2) | Some(GuideProbe.PWFS1) =>
                VisualizationStyles.GmosCcdVisible |+| VisualizationStyles.PwfsProbeArmVisible
              case _                                               =>
                VisualizationStyles.GmosCcdVisible

            (probeVisibilityCss,
             GmosGeometry
               .gmosGeometry(
                 baseCoords,
                 vizConf.map(_.posAngle),
                 vizConf.map(_.configuration),
                 PortDisposition.Side,
                 vizConf.flatMap(_.guideProbe),
                 selectedGS,
                 patrolFieldIntersection,
                 candidatesVisibilityCss
               )
            ).some
          case ObservingModeType.Igrins2LongSlit                                         =>
            val probeVisibilityCss = vizConf.flatMap(_.guideProbe) match
              case Some(GuideProbe.PWFS2) | Some(GuideProbe.PWFS1) =>
                VisualizationStyles.PwfsProbeArmVisible
              case _                                               =>
                Css.Empty

            (probeVisibilityCss,
             Igrins2Geometry.igrins2Geometry(
               baseCoords,
               vizConf.map(_.posAngle),
               vizConf.flatMap(_.guideProbe),
               selectedGS,
               patrolFieldIntersection,
               candidatesVisibilityCss
             )
            ).some
          case ObservingModeType.GhostIfu                                                =>
            val probeVisibilityCss = VisualizationStyles.GhostIfuPatrolFieldVisible |+|
              (vizConf.flatMap(_.guideProbe) match
                case Some(GuideProbe.PWFS2) | Some(GuideProbe.PWFS1) =>
                  VisualizationStyles.PwfsProbeArmVisible
                case _                                               =>
                  Css.Empty)

            val ifu1Coords = slotCoords.get(SlotId.GhostIfu1)
            val ifu2Coords = slotCoords.get(SlotId.GhostIfu2)

            // Only force the (empty) IFU2 patrol field once IFU1 is assigned, i.e. the mode is
            // accepted with a science target. Otherwise the preview would show IFU2 but not IFU1.
            val forceShowIfu2 =
              ifu1Coords.isDefined && vizConf.exists(GhostSkySlot.isIfu2AvailableForSky)

            (probeVisibilityCss,
             GhostGeometry.ghostGeometry(
               baseCoords,
               vizConf.map(_.posAngle),
               vizConf.flatMap(_.guideProbe),
               selectedGS,
               patrolFieldIntersection,
               candidatesVisibilityCss,
               ifu1Coords,
               ifu2Coords,
               selectedSlot.contains(SlotId.GhostIfu1),
               selectedSlot.contains(SlotId.GhostIfu2),
               forceShowIfu2
             )
            ).some
          case ObservingModeType.GnirsImaging | ObservingModeType.GnirsLongSlit |
              ObservingModeType.GnirsIfu =>
            val probeVisibilityCss = vizConf.flatMap(_.guideProbe) match
              case Some(GuideProbe.PWFS2) | Some(GuideProbe.PWFS1) =>
                VisualizationStyles.PwfsProbeArmVisible
              case _                                               =>
                Css.Empty

            (probeVisibilityCss,
             GnirsGeometry.gnirsGeometry(
               baseCoords,
               vizConf.map(_.posAngle),
               vizConf.map(_.configuration),
               vizConf.flatMap(_.guideProbe),
               vizConf.flatMap(_.altairMode),
               selectedGS,
               patrolFieldIntersection,
               candidatesVisibilityCss
             )
            ).some
          case _: VisitorObservingModeType                                               =>
            val probeVisibilityCss = vizConf.flatMap(_.guideProbe) match
              case Some(GuideProbe.PWFS2) | Some(GuideProbe.PWFS1) =>
                VisualizationStyles.PwfsProbeArmVisible
              case _                                               =>
                Css.Empty

            (probeVisibilityCss,
             VisitorGeometry.visitorGeometry(
               baseCoords,
               vizConf.map(_.posAngle),
               vizConf.map(_.configuration),
               vizConf.flatMap(_.guideProbe),
               selectedGS,
               patrolFieldIntersection,
               candidatesVisibilityCss
             )
            ).some
          case ObservingModeType.ScorpioLongSlit | ObservingModeType.ScorpioImaging      =>
            val probeVisibilityCss = vizConf.flatMap(_.guideProbe) match
              case Some(GuideProbe.PWFS2) | Some(GuideProbe.PWFS1) =>
                VisualizationStyles.PwfsProbeArmVisible
              case _                                               =>
                Css.Empty

            (probeVisibilityCss,
             ScorpioGeometry.scorpioGeometry(
               baseCoords,
               vizConf.map(_.posAngle),
               conf,
               vizConf.map(_.configuration),
               vizConf.flatMap(_.guideProbe),
               selectedGS,
               patrolFieldIntersection,
               candidatesVisibilityCss
             )
            ).some
          case _: ExchangeObservingModeType | _: DaytimeCalibrationObservingModeType     =>
            none
  }.map(_.value)
