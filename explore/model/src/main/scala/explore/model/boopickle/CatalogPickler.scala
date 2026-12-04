// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.model.boopickle

import boopickle.DefaultBasic.*
import cats.syntax.all.*
import eu.timepit.refined.*
import explore.model.AgsResult
import lucuma.ags.AcquisitionOffsets
import lucuma.ags.AgsAnalysis
import lucuma.ags.AgsParams
import lucuma.ags.GuideStarCandidate
import lucuma.ags.GuideStarId
import lucuma.ags.GuidedOffset
import lucuma.ags.ScienceOffsets
import lucuma.catalog.AngularSize
import lucuma.catalog.BlindOffsetCandidate
import lucuma.catalog.BlindOffsetLimits
import lucuma.catalog.CatalogTargetResult
import lucuma.catalog.GaiaStellarParameters
import lucuma.core.enums.Flamingos2Fpu
import lucuma.core.enums.GuideProbe
import lucuma.core.geom.Area
import lucuma.core.geom.ShapePolygon
import lucuma.core.geom.offsets.OffsetPosition
import lucuma.core.model.CatalogInfo
import lucuma.core.model.Target
import lucuma.core.model.sequence.flamingos2.Flamingos2FpuMask
import lucuma.core.model.sequence.gmos.GmosIfuFpu
import lucuma.schemas.model.CoordinatesAt

// Boopicklers for catalog related types
trait CatalogPicklers extends ItcPicklers:

  // A catalog star is pickled as its bare source id, to keep the cached candidates small.
  given Pickler[GuideStarId] =
    transformPickler[GuideStarId, Either[Long, Option[Target.Id]]](
      _.fold(GuideStarId.GaiaDr3(_), GuideStarId.ObservationTarget(_))
    ):
      case GuideStarId.GaiaDr3(sourceId)           => sourceId.asLeft
      case GuideStarId.ObservationTarget(targetId) => targetId.asRight

  given Pickler[GuideStarCandidate] = generatePickler

  given Pickler[OffsetPosition] = generatePickler

  given picklerGmosImaging: Pickler[AgsParams.GmosImaging] = generatePickler
  given Pickler[AgsParams.GmosLongSlit]                    = generatePickler
  given Pickler[GmosIfuFpu.North]                          = generatePickler
  given Pickler[GmosIfuFpu.South]                          = generatePickler

  given Pickler[GmosIfuFpu] =
    compositePickler[GmosIfuFpu]
      .addConcreteType[GmosIfuFpu.North]
      .addConcreteType[GmosIfuFpu.South]

  given picklerGmosIfu: Pickler[AgsParams.GmosIfu] = generatePickler

  given Pickler[Flamingos2FpuMask.Imaging.type] = generatePickler
  given Pickler[Flamingos2FpuMask.Builtin]      = generatePickler
  given Pickler[Flamingos2FpuMask.Custom]       = generatePickler
  given Pickler[Flamingos2FpuMask]              =
    compositePickler[Flamingos2FpuMask]
      .addConcreteType[Flamingos2FpuMask.Imaging.type]
      .addConcreteType[Flamingos2FpuMask.Builtin]
      .addConcreteType[Flamingos2FpuMask.Custom]

  given Pickler[AgsParams.Igrins2LongSlit] = generatePickler

  given Pickler[AgsParams.GnirsLongSlit] = generatePickler

  given Pickler[AgsParams.GmosMos] = generatePickler

  given picklerGnirsImaging: Pickler[AgsParams.GnirsImaging] = generatePickler

  given picklerGnirsIfu: Pickler[AgsParams.GnirsIfu] = generatePickler

  given Pickler[AgsParams.Flamingos2LongSlit] = generatePickler

  given Pickler[AgsParams.Flamingos2Mos] = generatePickler

  given picklerF2Imaging: Pickler[AgsParams.Flamingos2Imaging] = generatePickler

  given picklerGhostIfu: Pickler[AgsParams.GhostIfu] = generatePickler

  given Pickler[AgsParams.Visitor] = generatePickler

  given Pickler[AgsParams.ScorpioLongSlit] = generatePickler

  given Pickler[AgsParams.ScorpioImaging] = generatePickler

  given Pickler[AgsParams] =
    compositePickler[AgsParams]
      .addConcreteType[AgsParams.GmosImaging]
      .addConcreteType[AgsParams.GmosLongSlit]
      .addConcreteType[AgsParams.GmosIfu]
      .addConcreteType[AgsParams.GmosMos]
      .addConcreteType[AgsParams.Flamingos2LongSlit]
      .addConcreteType[AgsParams.Flamingos2Imaging]
      .addConcreteType[AgsParams.Flamingos2Mos]
      .addConcreteType[AgsParams.Igrins2LongSlit]
      .addConcreteType[AgsParams.GnirsLongSlit]
      .addConcreteType[AgsParams.GnirsImaging]
      .addConcreteType[AgsParams.GnirsIfu]
      .addConcreteType[AgsParams.GhostIfu]
      .addConcreteType[AgsParams.Visitor]
      .addConcreteType[AgsParams.ScorpioLongSlit]
      .addConcreteType[AgsParams.ScorpioImaging]

  given Pickler[Area] =
    transformPickler((x: Long) =>
      Area.fromMicroarcsecondsSquared.getOption(x).getOrElse(sys.error("Cannot unpickle"))
    )(
      _.toMicroarcsecondsSquared
    )

  given Pickler[AgsAnalysis.Usable] = generatePickler

  given Pickler[ShapePolygon] = generatePickler

  given Pickler[AgsResult] = generatePickler

  given Pickler[GuidedOffset] = picklerNewType(GuidedOffset)

  given Pickler[AcquisitionOffsets] = picklerNewType(AcquisitionOffsets)

  given Pickler[ScienceOffsets] = picklerNewType(ScienceOffsets)

  given Pickler[CatalogInfo] = generatePickler

  given Pickler[Target.Sidereal] = generatePickler

  given Pickler[AngularSize] = generatePickler

  given Pickler[CatalogTargetResult] = generatePickler

  given Pickler[BlindOffsetLimits] = generatePickler

  given Pickler[GaiaStellarParameters] = generatePickler

  given Pickler[BlindOffsetCandidate] = generatePickler

  given Pickler[CoordinatesAt] = generatePickler

object CatalogPicklers extends CatalogPicklers
