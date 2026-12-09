// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.validations

import cats.syntax.all.*
import crystal.react.View
import crystal.react.hooks.*
import explore.Icons
import explore.common.UserPreferencesQueries.TableStore
import explore.components.AutoHeightTable
import explore.components.ui.ExploreStyles
import explore.model.AppContext
import explore.model.DismissedWarnings
import explore.model.Focused
import explore.model.Observation
import explore.model.ObservationList
import explore.model.enums.AppTab
import explore.model.enums.ObsValidationSeverity
import explore.model.enums.TableId
import explore.model.enums.TileSizeState
import explore.model.reusability.given
import explore.observationtree.focusObs
import explore.render.given
import explore.render.validationSeverityIcon
import japgolly.scalajs.react.*
import japgolly.scalajs.react.vdom.ImplicitsFromRaw.vdomNodeFromRawReactNode
import japgolly.scalajs.react.vdom.html_<^.*
import lucuma.core.enums.ObservationValidationCode
import lucuma.core.model.ObservationValidation
import lucuma.core.model.Program
import lucuma.core.model.User
import lucuma.react.common.ReactFnProps
import lucuma.react.primereact.*
import lucuma.react.primereact.tooltip.*
import lucuma.react.resizeDetector.hooks.*
import lucuma.react.syntax.*
import lucuma.react.table.*
import lucuma.ui.primereact.*
import lucuma.ui.syntax.render.*
import lucuma.ui.table.*
import lucuma.ui.table.hooks.*
import monocle.Focus

import scala.scalajs.js

case class ObservationValidationsTableTileState(
  toggleAllRows:   Boolean => Callback,
  visibleRowCount: Int
)

object ObservationValidationsTableTileState:
  val Empty: ObservationValidationsTableTileState =
    ObservationValidationsTableTileState(_ => Callback.empty, 0)

  val visibleRowCount = Focus[ObservationValidationsTableTileState](_.visibleRowCount)

case class ObservationValidationsTableBody(
  userId:            Option[User.Id],
  programId:         Program.Id,
  observations:      View[ObservationList],
  dismissedWarnings: View[DismissedWarnings],
  isStaff:           Boolean,
  tileState:         View[ObservationValidationsTableTileState]
) extends ReactFnProps(ObservationValidationsTableBody.component)

object ObservationValidationsTableBody {
  import ValidationsTableRow.*

  private type Props = ObservationValidationsTableBody

  // The dismissed warnings change while the table is mounted, so they travel as table metadata
  // rather than being captured by the column closures.
  private case class TableMeta(dismissedWarnings: View[DismissedWarnings], isStaff: Boolean)

  private val ColDef =
    ColumnDef[Expandable[ValidationsTableRow]].WithTableMeta[TableMeta]

  private val ObservationIdColumnId      = ColumnId("observation_id")
  private val ObservationTitleColumnId   = ColumnId("observation_title")
  private val ObservationStateColumnId   = ColumnId("observation_state")
  private val ValidationCodeColumnId     = ColumnId("validation_code")
  private val ValidationSeverityColumnId = ColumnId("validation_severity")
  private val ValidationMessageColumnId  = ColumnId("validation_message")

  private val columnNames: Map[ColumnId, String] = Map(
    ObservationIdColumnId      -> "Observation Id",
    ObservationTitleColumnId   -> "Title",
    ObservationStateColumnId   -> "State",
    ValidationCodeColumnId     -> "Category",
    ValidationSeverityColumnId -> "Severity",
    ValidationMessageColumnId  -> "Validation"
  )

  private def messagesTailRows(
    obsId: Observation.Id,
    ov:    ObservationValidation
  ): List[Expandable[ValidationsTableRow]] =
    ov.messages.tail.map(m => Expandable(MessageRow(obsId, ov.code, m))).toList

  private def column[V](id: ColumnId, accessor: ValidationsTableRow => V): ColDef.TypeFor[V] =
    ColDef(id, r => accessor(r.value), columnNames(id))

  private val component =
    ScalaFnComponent[Props]: props =>
      for
        ctx  <- useGivenContext(AppContext)
        // columns
        cols <- useMemo(()): _ =>
                  def obsUrl(obsId: Observation.Id): String    =
                    ctx.router.pageUrl(
                      (AppTab.Observations, props.programId, Focused.singleObs(obsId)).some
                    )
                  def goToObs(obsId: Observation.Id): Callback =
                    focusObs(props.programId, obsId.some)

                  def toggleAll(
                    row: Row[Expandable[ValidationsTableRow], TableMeta, ?, Nothing]
                  ): Callback =
                    row.toggleExpanded() *> row.subRows.traverse(r => toggleAll(r)).void

                  List(
                    ColDef(
                      ColumnId("expander"),
                      cell = cell =>
                        ExpanderColumn.cell(
                          canExpand = cell.row.original.value.isObsRow && cell.row.getCanExpand(),
                          expanded = cell.row.getIsExpanded(),
                          toggle = toggleAll(cell.row)
                        ),
                      enableResizing = false
                    ).withSize(30.toPx),
                    column(ObservationIdColumnId, _.forObs(_.obs.id))
                      .withCell(cell =>
                        cell.value.map: oid =>
                          <.a(^.href := obsUrl(oid),
                              ^.onClick ==> (_.preventDefaultCB *> goToObs(oid)),
                              oid.toString
                          )
                      )
                      .withSize(50.toPx),
                    column(ObservationStateColumnId, _.forObs(_.obs.workflow.value.state))
                      .withMaxSize(50.toPx),
                    column(ObservationTitleColumnId, _.forObs(_.obs.title)).withCell(_.value),
                    ColDef(
                      ValidationCodeColumnId,
                      cell = cell => cell.row.original.value.category(cell.row.getIsExpanded()),
                      header = columnNames(ValidationCodeColumnId)
                    ),
                    ColDef(
                      ValidationSeverityColumnId,
                      cell = cell =>
                        cell.table.options.meta.map: meta =>
                          cell.row.original.value.severity(
                            cell.row.getIsExpanded(),
                            meta.dismissedWarnings,
                            meta.isStaff
                          ),
                      header = columnNames(ValidationSeverityColumnId)
                    ).withSize(200.toPx),
                    ColDef(
                      ValidationMessageColumnId,
                      cell = cell => cell.row.original.value.message(cell.row.getIsExpanded()),
                      header = columnNames(ValidationMessageColumnId)
                    )
                  )

        // Rows
        rows    <- useMemo(props.observations.get.values.toList):
                     // We don't want to show inactive observations here, nor ones related to configuration requests
                     _.filter: obs =>
                       !obs.isInactive && obs.hasValidationErrors && !obs.hasConfigurationRequestError
                     .map: obs =>
                       Expandable(
                         ObsRow(obs),
                         if (obs.workflow.value.validationErrors.size > 1)
                           // only include the tails for messages and validations. The head will be shown in the "parent" row.
                           messagesTailRows(obs.id, obs.workflow.value.validationErrors.head) ++
                             obs.workflow.value.validationErrors.tail
                               .map(v =>
                                 Expandable(
                                   ValidationRow(obs, v),
                                   messagesTailRows(obs.id, v)
                                 )
                               )
                         else Nil
                       )
        table   <- useReactTableWithStateStore:
                     TableOptionsWithStateStore(
                       TableOptions(
                         cols,
                         rows,
                         enableExpanding = true,
                         initialState = TableState(expanded = Expanded.AllRows),
                         getSubRows = (row, _) => row.subRows,
                         getRowId = (row, _, _) => RowId(row.value.rowId),
                         meta = TableMeta(props.dismissedWarnings, props.isStaff)
                       ),
                       TableStore(props.userId, TableId.ObservationValidations)
                     )
        _       <- useEffectOnMount:
                     val cb = (a: Boolean) => table.toggleAllRowsExpanded(a)
                     props.tileState.mod(_.copy(toggleAllRows = cb))
        // Expanding or collapsing rows changes the height the tile has to give the table
        _       <- useEffectWithDeps(table.getRowModel().rows.length): rowCount =>
                     props.tileState
                       .zoom(ObservationValidationsTableTileState.visibleRowCount)
                       .set(rowCount)
        resizer <- useResizeDetector
      yield
        val emptyMessage = <.div("There are no Observation Warnings or Errors.")
        if rows.isEmpty then
          PrimeTable(
            table,
            striped = true,
            compact = Compact.Very,
            hoverableRows = false,
            emptyMessage = emptyMessage
          )
        else
          PrimeAutoHeightVirtualizedTable(
            table,
            _ => AutoHeightTable.RowHeightPx.toPx,
            striped = true,
            compact = Compact.Very,
            containerRef = resizer.ref,
            emptyMessage = emptyMessage
          )

  enum ValidationsTableRow {
    case ObsRow(
      obs: Observation
    )

    case ValidationRow(
      obs:        Observation,
      validation: ObservationValidation
    )

    case MessageRow(
      obsId:   Observation.Id,
      code:    ObservationValidationCode,
      message: String
    )

    def isObsRow: Boolean =
      this match
        case r: ObsRow => true
        case _         => false

    def fold[A](f: ObsRow => A, g: ValidationRow => A, h: MessageRow => A): A =
      this match
        case r: ObsRow        => f(r)
        case r: ValidationRow => g(r)
        case r: MessageRow    => h(r)

    def forObs[A](f: ObsRow => A): js.UndefOr[A] =
      fold(r => f(r), _ => js.undefined, _ => js.undefined)

    def rowId: String =
      fold(
        _.obs.id.toString,
        r => s"${r.obs.id}-${r.validation.code.tag}",
        r => s"${r.obsId}-${r.code.tag}-${r.message}"
      )

    private def categoryCell(validations: ObservationValidation*) =
      <.span(validations.map(_.code.name).mkString(", "))
        .withTooltip(
          content = <.div(validations.toList.toTagMod(using ov => <.div(ov.code.description)))
        )

    def category(isExpanded: Boolean): VdomElement =
      fold(
        r =>
          if (isExpanded)
            categoryCell(r.obs.workflow.value.validationErrors.head) // head is safe here
          else categoryCell(r.obs.workflow.value.validationErrors*),
        r => categoryCell(r.validation),
        _ => <.span()
      )

    private def severityCell(severity: ObsValidationSeverity): VdomElement =
      <.span(severity.renderVdom)

    // Staff can dismiss a warning, which dismisses that code for the whole program.
    private def codeSeverityCell(
      obs:               Observation,
      code:              ObservationValidationCode,
      dismissedWarnings: View[DismissedWarnings],
      isStaff:           Boolean
    ): VdomElement =
      val severity = obs.severityOf(code, dismissedWarnings.get)
      code.asWarning
        .filter(_ => isStaff)
        .fold(severityCell(severity)): warning =>
          val id = s"${obs.id}-${warning.tag}-dismissed"
          <.div(ExploreStyles.ValidationSeverityWithDismiss)(
            <.span(validationSeverityIcon(severity), " ", severity.label),
            <.span(LucumaPrimeStyles.CheckboxWithLabel)(
              Checkbox(
                id = id,
                checked = severity === ObsValidationSeverity.DismissedWarning,
                onChange = dismiss =>
                  dismissedWarnings.mod(ws => if dismiss then ws + warning else ws - warning)
              ),
              <.label(^.htmlFor := id, "Dismissed")
            )
          )

    def severity(
      isExpanded:        Boolean,
      dismissedWarnings: View[DismissedWarnings],
      isStaff:           Boolean
    ): VdomElement =
      fold(
        r =>
          // Collapsed observation rows aggregate all of the observation's validations, so they
          // show the observation-level (most severe) severity. Expanded ones show only the head,
          // mirroring the category and message cells. Only rows for a single validation can be
          // dismissed.
          val validations = r.obs.workflow.value.validationErrors
          if (isExpanded || validations.size === 1)
            validations.headOption
              .fold(<.span())(ov => codeSeverityCell(r.obs, ov.code, dismissedWarnings, isStaff))
          else r.obs.validationSeverity(dismissedWarnings.get).fold(<.span())(severityCell)
        ,
        r => codeSeverityCell(r.obs, r.validation.code, dismissedWarnings, isStaff),
        _ => <.span()
      )

    def message(isExpanded: Boolean): String =
      fold(
        r =>
          if (isExpanded)
            r.obs.workflow.value.validationErrors.headOption.map(_.messages.head).orEmpty
          else r.obs.workflow.value.validationErrors.flatMap(_.messages.toList).mkString(", "),
        r =>
          if (isExpanded) r.validation.messages.head
          else r.validation.messages.mkString_(", "),
        _.message
      )
  }
}

case class ObservationValidationsTableTitle(
  tileState: View[ObservationValidationsTableTileState],
  tileSize:  TileSizeState
) extends ReactFnProps(ObservationValidationsTableTitle.component)

object ObservationValidationsTableTitle:
  private type Props = ObservationValidationsTableTitle

  private val component = ScalaFnComponent[Props]: p =>
    if (p.tileSize === TileSizeState.Minimized)
      EmptyVdom
    else
      <.div(
        ExploreStyles.TableSelectionToolbar,
        Button(
          size = Button.Size.Small,
          icon = Icons.SquarePlus,
          tooltip = "Expand All",
          onClick = p.tileState.get.toggleAllRows(true)
        ).compact,
        Button(
          size = Button.Size.Small,
          icon = Icons.SquareMinus,
          tooltip = "Collapse All",
          onClick = p.tileState.get.toggleAllRows(false)
        ).compact
      )
