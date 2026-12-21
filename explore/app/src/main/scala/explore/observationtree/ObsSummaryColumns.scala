// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.observationtree

import cats.Order
import cats.Order.given
import cats.syntax.all.*
import eu.timepit.refined.cats.given
import eu.timepit.refined.types.numeric.PosInt
import explore.Icons
import explore.components.ui.ExploreStyles
import explore.model.AppRouter
import explore.model.Focused
import explore.model.Group
import explore.model.Observation
import explore.model.display.given
import explore.model.enums.AppTab
import explore.model.syntax.all.*
import explore.syntax.ui.*
import japgolly.scalajs.react.*
import japgolly.scalajs.react.vdom.html_<^.*
import lucuma.core.enums.GroupStandingStatus
import lucuma.core.math.validation.MathValidators
import lucuma.core.model.Program
import lucuma.core.syntax.display.*
import lucuma.core.util.CalculatedValue
import lucuma.core.util.CalculationState
import lucuma.core.util.TimeSpan
import lucuma.react.primereact.Tooltip
import lucuma.react.primereact.tooltip.*
import lucuma.react.syntax.*
import lucuma.react.table.*
import lucuma.schemas.model.TargetWithId
import lucuma.ui.format.TimeSpanFormatter.HoursMinutesAbbreviation
import lucuma.ui.table.*

import scala.collection.immutable.TreeSeqMap

object ObsSummaryColumns:
  import ObsSummaryRow.*

  private val ColDef =
    ColumnDef[Expandable[ObsSummaryRow]].WithColumnFilters.WithGlobalFilter[String]

  protected[observationtree] val ObservationIdColumnId = ColumnId("observation_id")
  protected[observationtree] val GroupColumnId         = ColumnId("group")
  protected[observationtree] val StateColumnId         = ColumnId("state")
  protected[observationtree] val StandingColumnId      = ColumnId("group_standing")
  protected[observationtree] val ScienceBandColumnId   = ColumnId("science_band")
  protected[observationtree] val ExpanderColumnId      = ColumnId("expander")
  protected[observationtree] val TargetTypeColumnId    = ColumnId("target_type")
  protected[observationtree] val TargetColumnId        = ColumnId("target")
  protected[observationtree] val ConstraintsColumnId   = ColumnId("constraints")
  protected[observationtree] val ConfigurationColumnId = ColumnId("configuration")
  protected[observationtree] val DurationColumnId      = ColumnId("duration")
  protected[observationtree] val RAColumnId            = ColumnId("ra")
  protected[observationtree] val DecColumnId           = ColumnId("dec")
  protected[observationtree] val SEDColumnId           = ColumnId("sed")
  protected[observationtree] val TooActivationColumnId = ColumnId("too_activation")
  // private val ValidationCheckColumnId = ColumnId("validation_check")
  // private val CompletionColumnId    = ColumnId("completion")
  // private val FindingChartColumnId  = ColumnId("finding_chart")
  // private val PriorityColumnId      = ColumnId("priority")
  // private val TimingWindowsColumnId = ColumnId("timing_windows")
  // private val ChargedTimeColumnId = ColumnId("charged_time")

  private val ColumnNames: TreeSeqMap[ColumnId, String] =
    TreeSeqMap(
      ExpanderColumnId      -> " ",
      ObservationIdColumnId -> "Observation Id",
      TargetTypeColumnId    -> "Target Type",
      TargetColumnId        -> "Targets",
      GroupColumnId         -> "Group",
      StateColumnId         -> "State",
      StandingColumnId      -> "Group Standing",
      ScienceBandColumnId   -> "Science Band",
      TooActivationColumnId -> "ToO Activation",
      RAColumnId            -> "RA",
      DecColumnId           -> "Dec",
      SEDColumnId           -> "SED",
      ConstraintsColumnId   -> "Constraints",
      ConfigurationColumnId -> "Configuration",
      DurationColumnId      -> "Duration"
    )

  protected[observationtree] val ColumnsExcludedFromVisibility: Set[ColumnId] =
    Set(ExpanderColumnId, ScienceBandColumnId)

  protected[observationtree] val SelectableColumnNames: List[(ColumnId, String)] =
    ColumnNames.filterNot((k, _) => ColumnsExcludedFromVisibility.contains(k)).toList

  protected[observationtree] val DefaultColVisibility: ColumnVisibility =
    ColumnVisibility(
      RAColumnId            -> Visibility.Hidden,
      DecColumnId           -> Visibility.Hidden,
      SEDColumnId           -> Visibility.Hidden,
      TooActivationColumnId -> Visibility.Hidden
    )

  def columns(pid: Program.Id)(using
    router: AppRouter
  ): List[ColumnDef[Expandable[ObsSummaryRow], ?, Nothing, WithFilterMethod, String, ?, ?]] =
    // For columns that only have data in the base observation row.
    def obsColumn[V](id: ColumnId, accessor: ObsRow => V): ColDef.TypeFor[Option[V]] =
      ColDef(id, v => v.value.fold(_ => none, accessor(_).some), ColumnNames(id))

    extension [A](name: String | (A, TargetWithId))
      def sortableValue =
        name match
          case s: String => s
          case (_, b)    => b.target.name.value

    extension (a: Option[CalculatedValue[Option[TimeSpan]]])
      def sortableTimeSpan: Option[TimeSpan] = a.flatMap(_.value)

    // Function for sorting the observation by observation ref index (if available) or
    // observation id. If either observation has an index, both should. The Observations
    // are Optional because of the Rows, but all "top level" rows have an Observation, so
    // it doesn't matter what we return for the case of None.
    val identifierSortFn: (Option[Observation], Option[Observation]) => Int = (oo1, oo2) =>
      (oo1, oo2) match
        case (Some(o1), Some(o2)) =>
          (o1.reference, o2.reference)
            .mapN: (r1, r2) =>
              Order[PosInt].compare(r1.observationIndex, r2.observationIndex)
            .getOrElse(Order[Observation.Id].compare(o1.id, o2.id))
        case _                    => 0

    // Column with expanded accessor. For rows that have data in the expanded target row.
    def mixedColumn[V](
      id:               ColumnId,
      accessor:         ObsRow => V,
      expandedAccessor: ExpandedTargetRow => V
    ): ColDef.TypeFor[V] =
      ColDef(id, v => v.value.fold(expandedAccessor, accessor), ColumnNames(id))

    def constraintUrl(constraintId: Observation.Id): String =
      router.pageUrl((AppTab.Constraints, pid, Focused.singleObs(constraintId)).some)

    def goToConstraint(constraintId: Observation.Id): Callback =
      router.pushPage(
        (AppTab.Constraints, pid, Focused.singleObs(constraintId)).some
      )

    def targetLink(obsId: Observation.Id, tWId: TargetWithId): VdomNode =
      val text = tWId.target.name.value
      router.routingLink(
        (AppTab.Observations, pid, Focused.singleObs(obsId, tWId.id.some)).some,
        text
      )

    // Displays the link to the observation. If the observation has a reference, the
    // contents are the reference index, otherwise the observation id is shown.
    def obsLink(obs: Observation): VdomNode =
      router.obsIdRoutingLink(
        pid,
        obs.id,
        contents = obs.reference.map(o =>
          // The style sets the width and aligns to the right.
          <.div(ExploreStyles.ObservationsSummaryIndexCol, "%6d".format(o.observationIndex.value))
        )
      )

    // Viable is quiet; a standing that rules the observation out is highlighted like the status of
    // the group deciding it. While the standing is recalculated, the last one is dimmed and
    // followed by a spinner.
    def standingCell(standing: CalculatedValue[GroupStandingStatus]): VdomNode =
      val label: VdomNode = standing.value match
        case GroupStandingStatus.Viable        =>
          <.span(ExploreStyles.ObsSummaryStandingViable, standing.value.shortName)
        case GroupStandingStatus.Complete      =>
          <.span(ExploreStyles.GroupStatusBadge |+| ExploreStyles.GroupStatusComplete)(
            Icons.CircleCheck,
            standing.value.shortName
          )
        case GroupStandingStatus.Unschedulable =>
          <.span(ExploreStyles.GroupStatusBadge |+| ExploreStyles.GroupStatusUnschedulable)(
            Icons.Ban,
            standing.value.shortName
          )

      val updating: Option[VdomNode] =
        standing
          .staleTooltip:
            if standing.state === CalculationState.Retry then "Retrying calculation"
            else "Awaiting new data from server."
          .map: tip =>
            <.span(Icons.Spinner.withSpin(true))
              .withTooltip(content = tip, position = Tooltip.Position.Left)
      <.span(ExploreStyles.ObsSummaryStanding)(<.span(standing.staleClass)(label), updating)

    def groupLink(group: Group): VdomNode =
      val text = group.name.map(_.toString).getOrElse(group.id.toString)
      router.routingLink(
        (AppTab.Observations, pid, Focused.group(group.id)).some,
        text
      )

    List(
      ColDef(
        ExpanderColumnId,
        cell = cell =>
          ExpanderColumn.cell(
            canExpand = cell.row.getCanExpand(),
            expanded = cell.row.getIsExpanded(),
            toggle = cell.row.getToggleExpandedHandler()
          ),
        enableResizing = false
      ).withSize(35.toPx),
      obsColumn(ObservationIdColumnId, _.obs)
        .withFilterMethod:
          FilterMethod.Text(_.foldMap(_.displayLabel))
        .withCell:
          _.value.map(obsLink)
        .sortableWith(identifierSortFn),
      ColDef(TargetTypeColumnId, _.value, ColumnNames(TargetTypeColumnId)).withoutHeader
        .withCell(_.value.iconWithTooltip)
        .withSize(35.toPx)
        .setEnableSorting(false.some),
      mixedColumn(
        TargetColumnId,
        r => r.obs.title,
        r => (r.obs.id, r.targetWithId)
      ).withFilterMethod(FilterMethod.Text(_.sortableValue))
        .withCell:
          _.value match
            case s: String => <.span(s)
            case (a, b)    => targetLink(a, b)
        .sortableBy(_.sortableValue),
      obsColumn(GroupColumnId, _.group)
        .withFilterMethod:
          FilterMethod.Text(
            _.flatten.foldMap(g => g.name.map(_.value).getOrElse(g.id.show))
          )
        .withCell:
          _.value.flatten.map(groupLink)
        .sortableBy(_.flatMap(_.flatMap(_.name))),
      // TODO: ValidationCheckColumnId
      obsColumn(StateColumnId, _.obs.workflow.value.state)
        .withFilterMethod(FilterMethod.Select(_.foldMap(_.toString)))
        .withCell(_.value.map(_.toString).orEmpty)
        .sortable,
      obsColumn(StandingColumnId, _.standing.map(_.map(_.status)))
        .withFilterMethod(FilterMethod.Select(_.flatten.foldMap(_.value.shortName)))
        .withCell(_.value.flatten.map(standingCell))
        .sortableBy(_.flatten.map(_.value)),
      obsColumn(ScienceBandColumnId, _.obs.scienceBand)
        .withFilterMethod(FilterMethod.Select(_.flatten.foldMap(_.shortName)))
        .withCell:
          _.value.flatten.fold("Not set")(_.shortName)
        .sortable,
      obsColumn(TooActivationColumnId, _.obs.tooActivation)
        .withFilterMethod(FilterMethod.Select(_.foldMap(_.shortName)))
        .withCell(_.value.map(_.shortName).orEmpty)
        .sortable,
      // TODO: CompletionColumnId
      mixedColumn(
        RAColumnId,
        // at visualization time, defaults to base coordinates
        r => r.coordsOrRegion.ra,
        r => r.coordsOrRegion.ra
      )
        .withFilterMethod:
          FilterMethod.Text: v =>
            v.foldMap(
              _.fold(_ => "",
                     _.fold(
                       _.format(MathValidators.roundedRA.reverseGet),
                       MathValidators.roundedRA.reverseGet(_)
                     )
              )
            )
        .withCell(_.value.format(MathValidators.roundedRA.reverseGet))
        .sortable,
      mixedColumn(
        DecColumnId,
        // at visualization time, defaults to base coordinates
        r => r.coordsOrRegion.dec,
        r => r.coordsOrRegion.dec
      )
        .withFilterMethod:
          FilterMethod.Text: v =>
            v.foldMap(
              _.fold(_ => "",
                     _.fold(
                       _.format(MathValidators.roundedDec.reverseGet),
                       MathValidators.roundedDec.reverseGet(_)
                     )
              )
            )
        .withCell(_.value.format(MathValidators.roundedDec.reverseGet))
        .sortable,
      // TODO: TimingColumnId
      ColDef(
        SEDColumnId,
        _.value
          .fold(_.targetWithId.target.some, _.targetWithId.map(_.target))
          .map(_.sedShortName),
        ColumnNames(SEDColumnId)
      ).withFilterMethod(FilterMethod.Select(_.orEmpty))
        .withCell(cell =>
          cell.value
            .filterNot(_ => cell.row.getCanExpand())
            .orEmpty
        )
        .sortable,
      obsColumn(ConstraintsColumnId, _.obs.constraints.summaryString)
        .withFilterMethod(FilterMethod.Select(_.orEmpty))
        .withCell: cell =>
          cell.value.map: constraintsSummary =>
            val id = cell.row.original.value.obs.id
            <.a(
              ^.href := constraintUrl(id),
              ^.onClick ==> (_.preventDefaultCB *> goToConstraint(id)),
              constraintsSummary
            ).withTooltip(content = constraintsSummary, position = Tooltip.Position.Top)
        .sortable,
      // TODO: FindingChartColumnId
      obsColumn(ConfigurationColumnId, _.obs.configurationSummary.orEmpty)
        .withFilterMethod(FilterMethod.Select(_.orEmpty))
        .withCell(cell =>
          val tt: Option[VdomNode] = cell.value.map(identity)
          <.span(cell.value.orEmpty)
            .withOptionalTooltip(content = tt, position = Tooltip.Position.Top.some)
        )
        .sortable,
      obsColumn(
        DurationColumnId,
        _.obs.execution.digest.programTimeEstimate
      ).withFilterMethod:
        FilterMethod.Text(_.flatMap(_.value).foldMap(HoursMinutesAbbreviation.format))
      .withCell:
          _.value.map: cv =>
            cv.value.map: d =>
              val text = HoursMinutesAbbreviation.format(d)
              <.span(text, cv.staleClass)
                .withOptionalTooltip(content = cv.staleTooltip,
                                     position = Tooltip.Position.Left.some
                )
        .sortableBy(_.sortableTimeSpan)
      // TODO: PriorityColumnId
      // TODO: ChargedTimeColumnId
    )
  end columns
