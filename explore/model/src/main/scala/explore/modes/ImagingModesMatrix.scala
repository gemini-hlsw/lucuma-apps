// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.modes

import cats.Eq
import cats.Order
import cats.data.NonEmptyList
import cats.derived.*
import cats.implicits.*
import eu.timepit.refined.types.string.NonEmptyString
import explore.model.SupportedInstruments
import explore.model.display
import io.circe.Decoder
import io.circe.refined.given
import lucuma.core.enums.*
import lucuma.core.math.Angle
import lucuma.core.math.Declination
import lucuma.core.model.ImageQuality
import lucuma.core.model.SourceProfile
import lucuma.itc.AltairParameters
import lucuma.odb.json.angle.decoder.given
import monocle.Getter
import monocle.Lens
import monocle.macros.GenLens

case class ImagingModeRow(
  id:               Option[Int], // we number the modes for the UI
  instrumentConfig: ItcInstrumentConfig,
  ao:               ModeAO,
  fov:              Angle,
  capability:       Option[ImagingCapability],
  altair:           Option[AltairMode],
  missingGuideStar: Boolean = false
) extends ModeRow derives Eq:
  val enabled: Boolean                                           =
    !missingGuideStar && SupportedInstruments.contains_(instrumentConfig.instrument)
  val instrumentLabel: String                                    =
    display.withAltairSuffix(instrumentConfig.instrumentLabel, altair)
  // Alopeke, Zorro and SCORPIO rows stand for their whole filter set, given as a comma separated
  // label
  private val visitorFilters: List[(String, Option[FilterType])] =
    instrumentConfig match
      case ItcInstrumentConfig.GenericImaging(
            Instrument.Alopeke | Instrument.Zorro | Instrument.Scorpio,
            label,
            _,
            _
          ) =>
        label.value
          .split(',')
          .toList
          .map(_.trim)
          .map(f => f -> ImagingModeRow.visitorFilterType.get(f))
      case _ =>
        Nil

  val filterTypes: Set[FilterType] =
    instrumentConfig match
      case ItcInstrumentConfig.GmosNorthImaging(filter, _, _) => Set(filter.filterType)
      case ItcInstrumentConfig.GmosSouthImaging(filter, _, _) => Set(filter.filterType)
      case ItcInstrumentConfig.GnirsImaging(filter = f)       => Set(f.filterType)
      case ItcInstrumentConfig.Flamingos2Imaging(filter = f)  => Set(f.filterType)
      case _                                                  => visitorFilters.flatMap(_._2).toSet

  // Visitor rows list only the filters of the selected widths; unknown filters are always listed
  def filterLabel(selected: Set[FilterType]): String =
    if selected.isEmpty || visitorFilters.isEmpty then instrumentConfig.filterStr
    else visitorFilters.collect { case (f, t) if t.forall(selected.contains) => f }.mkString(",")

  def withAltairParameters(
    parameters: Map[AltairMode, AltairParameters]
  ): ImagingModeRow =
    AltairModeRows
      .instrumentConfigWith(instrumentConfig, altair, parameters)
      .fold(copy(missingGuideStar = true)): i =>
        copy(instrumentConfig = i, missingGuideStar = false)

  // Sets the GMOS ccd mode the ODB would default to for these targets.
  def withDefaultCcdMode(
    profiles:     Option[NonEmptyList[SourceProfile]],
    imageQuality: ImageQuality.Preset
  ): ImagingModeRow =
    profiles.fold(this): ps =>
      copy(instrumentConfig = instrumentConfig.withDefaultCcdMode(ps, imageQuality.toImageQuality))

object ImagingModeRow {

  // Alopeke and Zorro filters as listed in the ODB imaging matrix
  // This risks a conflict if the filters were to change upstream
  // but it was decided to do this rather than create full enums for those
  val visitorFilterType: Map[String, FilterType] =
    List("u", "g", "r", "i", "z").map(_ -> FilterType.BroadBand).toMap ++
      List("EO466", "EO562", "EO716", "EO832", "Halpha").map(_ -> FilterType.NarrowBand)

  val id: Lens[ImagingModeRow, Option[Int]] = GenLens[ImagingModeRow](_.id)

  val instrumentConfig: Lens[ImagingModeRow, ItcInstrumentConfig] =
    GenLens[ImagingModeRow](_.instrumentConfig)

  val instrument: Getter[ImagingModeRow, Instrument] =
    instrumentConfig.andThen(ItcInstrumentConfig.instrument)

  val ao: Lens[ImagingModeRow, ModeAO] = GenLens[ImagingModeRow](_.ao)

  val fov: Lens[ImagingModeRow, Angle] = GenLens[ImagingModeRow](_.fov)

  val capability: Lens[ImagingModeRow, Option[ImagingCapability]] =
    GenLens[ImagingModeRow](_.capability)

  val altair: Lens[ImagingModeRow, Option[AltairMode]] =
    GenLens[ImagingModeRow](_.altair)

  val filter: Getter[ImagingModeRow, ItcInstrumentConfig#Filter] =
    instrumentConfig.andThen(ItcInstrumentConfig.filter)

  // decoders for instruments are used locally as they are not lawful
  private given Decoder[ItcInstrumentConfig.GmosNorthImaging] =
    _.downField("filter")
      .as[GmosNorthFilter]
      .map(filter =>
        ItcInstrumentConfig.GmosNorthImaging(filter, ItcInstrumentConfig.PlaceholderEtm)
      )

  private given Decoder[ItcInstrumentConfig.GmosSouthImaging] =
    _.downField("filter")
      .as[GmosSouthFilter]
      .map(filter =>
        ItcInstrumentConfig.GmosSouthImaging(filter, ItcInstrumentConfig.PlaceholderEtm)
      )

  private given Decoder[ItcInstrumentConfig.Flamingos2Imaging] =
    _.downField("filter")
      .as[Flamingos2Filter]
      .map(filter =>
        ItcInstrumentConfig.Flamingos2Imaging(filter, ItcInstrumentConfig.PlaceholderEtm)
      )

  private given Decoder[ItcInstrumentConfig.GnirsImaging] = c =>
    for {
      filter <- c.downField("filter").as[GnirsFilter]
      camera <- c.downField("camera").as[GnirsCamera]
    } yield ItcInstrumentConfig.GnirsImaging(
      filter,
      camera,
      ItcInstrumentConfig.PlaceholderEtm,
      ItcInstrumentConfig.PlaceholderCoadds,
      none
    )

  given Decoder[ImagingModeRow] = c =>
    for {
      inst        <- c.downField("instrument").as[Instrument]
      ao          <- c.downField("adaptiveOptics").as[Boolean]
      fov         <- c.downField("fov").as[Angle]
      capability  <- c.downField("capability").as[Option[ImagingCapability]]
      site        <- c.downField("site").as[Site]
      filterLabel <- c.downField("filterLabel").as[NonEmptyString]
      gmosNorth   <- c.downField("gmosNorth").as[Option[ItcInstrumentConfig.GmosNorthImaging]]
      gmosSouth   <- c.downField("gmosSouth").as[Option[ItcInstrumentConfig.GmosSouthImaging]]
      flamingos2  <- c.downField("flamingos2").as[Option[ItcInstrumentConfig.Flamingos2Imaging]]
      gnirs       <- c.downField("gnirs").as[Option[ItcInstrumentConfig.GnirsImaging]]
    } yield {
      val cfg: ItcInstrumentConfig = gmosNorth
        .orElse(gmosSouth)
        .orElse(flamingos2)
        .orElse(gnirs)
        // Alopeke and Zorro only have a label field
        .getOrElse(ItcInstrumentConfig.GenericImaging(inst, filterLabel, site, capability))
      ImagingModeRow(none, cfg, ModeAO(ao), fov, capability, none)
    }
}

case class ImagingModesMatrix(matrix: List[ImagingModeRow]) derives Eq:
  // The instruments that can appear in this matrix, for the UI's instrument filter.
  lazy val instruments: Set[Instrument] =
    matrix.map(_.instrumentConfig.instrument).toSet

  def filtered(
    minimumFov:  Option[Angle],
    filterTypes: Set[FilterType],
    capability:  Option[ImagingCapability],
    declination: Option[Declination] = None,
    instrument:  Option[Instrument] = None
  ): List[ImagingModeRow] =
    import explore.model.syntax.all.*
    given Order[Angle]                    = Angle.AngleOrder
    val filter: ImagingModeRow => Boolean = r =>
      minimumFov.forall(fov => r.fov >= fov) &&
        (filterTypes.isEmpty || r.filterTypes.exists(filterTypes.contains)) &&
        capability.forall(r.capability.contains) &&
        declination.forall(r.instrumentConfig.site.inPreferredDeclination) &&
        instrument.forall(_ === r.instrumentConfig.instrument)
    matrix.filter(filter)

object ImagingModesMatrix:
  val empty: ImagingModesMatrix = ImagingModesMatrix(Nil)
