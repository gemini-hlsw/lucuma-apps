// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.programs

import cats.Order.given
import cats.syntax.all.*
import explore.model.AppRouter
import explore.model.Observation
import explore.model.TargetList
import explore.render.schedulingModeBadge
import explore.syntax.ui.*
import japgolly.scalajs.react.*
import japgolly.scalajs.react.vdom.html_<^.*
import lucuma.core.math.validation.MathValidators
import lucuma.core.model.Configuration
import lucuma.core.model.Configuration.ObservingMode.*
import lucuma.core.model.Program
import lucuma.core.syntax.display.*
import lucuma.odb.syntax.observingModeType.*
import lucuma.react.syntax.*
import lucuma.react.table.*

case class ConfigurationTableColumnBuilder[D, TM, CM, TF](colDef: ColumnDef.Applied[D, TM, CM, TF]):
  import ConfigurationTableColumnBuilder.*

  def configurationColumns(getConfiguration: D => Configuration) =
    def configurationColumn[V](
      id:       ColumnId,
      accessor: Configuration => V
    ) = colDef(id, r => accessor(getConfiguration(r)), ColumnNames(id))

    val raFormat  = MathValidators.roundedRA.reverseGet
    val decFormat = MathValidators.roundedDec.reverseGet

    List(
      configurationColumn(RAColumnId, _.target.bimap(_.ra, _.raArc))
        .withCell(_.value.fold(raFormat(_), _.format(raFormat)))
        .withSize(110.toPx)
        .sortable,
      configurationColumn(DecColumnId, _.target.bimap(_.dec, _.decArc))
        .withCell(_.value.fold(decFormat(_), _.format(decFormat)))
        .withSize(110.toPx)
        .sortable,
      configurationColumn(InstrumentColumnId, _.observingMode.tpe.instrumentOption.map(_.shortName))
        .withCell(_.value.orEmpty)
        .withSize(110.toPx)
        .sortable,
      configurationColumn(FPUColumnId, _.observingMode.fpu).withSize(110.toPx).sortable,
      configurationColumn(ConfigurationColumnId, _.observingMode.details)
        .withSize(200.toPx)
        .sortable,
      configurationColumn(AltairColumnId, _.altair.foldMap(_.shortName))
        .withSize(100.toPx)
        .sortable,
      configurationColumn(ImageQualityColumnId, _.conditions.imageQuality)
        .withCell(_.value.shortName)
        .withSize(80.toPx)
        .sortable,
      configurationColumn(CloudExtinctionColumnId, _.conditions.cloudExtinction)
        .withCell(_.value.shortName)
        .withSize(80.toPx)
        .sortable,
      configurationColumn(SkyBackgroundColumnId, _.conditions.skyBackground)
        .withCell(_.value.label)
        .withSize(80.toPx)
        .sortable,
      configurationColumn(WaterVaporColumnId, _.conditions.waterVapor)
        .withCell(_.value.label)
        .withSize(80.toPx)
        .sortable,
      configurationColumn(SchedulingModeColumnId, _.schedulingMode)
        .withCell(c => schedulingModeBadge(c.value).getOrElse(EmptyVdom))
        .withSize(130.toPx)
        .sortable
    )

  def obsListColumn(
    accessor:  D => List[Observation],
    programId: Program.Id
  )(using router: AppRouter): colDef.TypeFor[List[Observation]] =
    colDef(ObservationsColumnId, accessor, ColumnNames(ObservationsColumnId))
      .withCell(c =>
        <.span(
          c.value
            .sortBy(_.id)
            .map(obs =>
              if (obs.isInactive)
                router.obsIdRoutingLink(programId, obs.id, contents = <.s(obs.id.show).some)
              else router.obsIdRoutingLink(programId, obs.id)
            )
            .mkReactFragment(", ")
        )
      )
      .withSize(150.toPx)
      .withEnableSorting(false)

  def targetColumn(accessor: D => String) =
    colDef(TargetColumnId, accessor, ColumnNames(TargetColumnId))
      .withSize(150.toPx)
      .sortable

object ConfigurationTableColumnBuilder {
  private val TargetColumnId          = ColumnId("target")
  private val RAColumnId              = ColumnId("ra")
  private val DecColumnId             = ColumnId("dec")
  private val InstrumentColumnId      = ColumnId("instrument")
  private val FPUColumnId             = ColumnId("fpu")
  private val ConfigurationColumnId   = ColumnId("configuration")
  private val AltairColumnId          = ColumnId("altair")
  private val ImageQualityColumnId    = ColumnId("image_quality")
  private val CloudExtinctionColumnId = ColumnId("cloud_extinction")
  private val SkyBackgroundColumnId   = ColumnId("sky_background")
  private val WaterVaporColumnId      = ColumnId("water_vapor")
  private val SchedulingModeColumnId  = ColumnId("scheduling_mode")
  private val ObservationsColumnId    = ColumnId("observations")

  val ColumnNames: Map[ColumnId, String] = Map(
    TargetColumnId          -> "Target",
    RAColumnId              -> "RA",
    DecColumnId             -> "Dec",
    InstrumentColumnId      -> "Instrument",
    FPUColumnId             -> "FPU",
    ConfigurationColumnId   -> "Configuration",
    AltairColumnId          -> "AO",
    ImageQualityColumnId    -> "IQ",
    CloudExtinctionColumnId -> "CC",
    SkyBackgroundColumnId   -> "SB",
    WaterVaporColumnId      -> "WV",
    SchedulingModeColumnId  -> "Scheduling",
    ObservationsColumnId    -> "Obs"
  )

  // Nod & shuffle is approved as part of the configuration, so it shows with the mode.
  private def withNodAndShuffle(name: String, isNodAndShuffle: Boolean): String =
    if isNodAndShuffle then s"$name N&S" else name

  extension (mode: Configuration.ObservingMode)
    def fpu: String = mode match
      case Flamingos2Imaging(_)    => "Imaging"
      case Flamingos2LongSlit(_)   => "LongSlit"
      case Flamingos2Mos(_)        => "MOS"
      case Igrins2LongSlit         => "LongSlit"
      case GhostIfu(_)             => "IFU"
      case GmosNorthLongSlit(_, n) => withNodAndShuffle("LongSlit", n)
      case GmosNorthImaging(_)     => "Imaging"
      case GmosNorthMos(_, n)      => withNodAndShuffle("MOS", n)
      case GmosSouthLongSlit(_, n) => withNodAndShuffle("LongSlit", n)
      case GmosSouthImaging(_)     => "Imaging"
      case GmosSouthMos(_, n)      => withNodAndShuffle("MOS", n)
      case GmosNorthIfu(_, _)      => "IFU"
      case GmosSouthIfu(_, _)      => "IFU"
      case GnirsLongSlit(_, _, _)  => "LongSlit"
      case GnirsIfu(_, _)          => "IFU"
      case GnirsImaging(_, _)      => "Imaging"
      case ScorpioLongSlit(_)      => "LongSlit"
      case ScorpioImaging(_)       => "Imaging"
      case Visitor(_, _)           => ""

    /**
     * A summary of every mode parameter that is subject to approval.
     */
    def details: String = mode match
      case Flamingos2Imaging(filters)            => filters.map(_.shortName).mkString(", ")
      case Flamingos2LongSlit(disperser)         => disperser.shortName
      case Flamingos2Mos(disperser)              => disperser.shortName
      case GhostIfu(resolutionMode)              => resolutionMode.shortName
      case GmosNorthImaging(filters)             => filters.map(_.shortName).mkString(", ")
      case GmosNorthLongSlit(grating, _)         => grating.shortName
      case GmosNorthMos(grating, _)              => grating.shortName
      case GmosSouthLongSlit(grating, _)         => grating.shortName
      case GmosSouthImaging(filters)             => filters.map(_.shortName).mkString(", ")
      case GmosSouthMos(grating, _)              => grating.shortName
      case GmosNorthIfu(grating, fpu)            => s"${grating.shortName}, ${fpu.shortName}"
      case GmosSouthIfu(grating, fpu)            => s"${grating.shortName}, ${fpu.shortName}"
      case GnirsLongSlit(grating, camera, prism) =>
        s"${grating.shortName}, ${camera.shortName}, ${prism.shortName}"
      case GnirsIfu(grating, fpu)                => s"${grating.shortName}, ${fpu.shortName}"
      case GnirsImaging(camera, filters)         =>
        s"${camera.shortName}: ${filters.map(_.shortName).mkString(", ")}"
      case Igrins2LongSlit                       => ""
      case ScorpioLongSlit(fpu)                  => fpu.shortName
      case ScorpioImaging(filters)               => filters.map(_.shortName).mkString(", ")
      case Visitor(_, _)                         => ""

  def targetName(observations: List[Observation], targets: TargetList): String =
    val targetNames =
      observations
        .flatMap(_.scienceTargetIds)
        .distinct
        .map(tid => targets.get(tid).map(_.target.name.value))
        .flattenOption
        .distinct
    targetNames match
      case head :: Nil  => head
      case head :: next => "<multiple>"
      case Nil          => "<none>"

}
