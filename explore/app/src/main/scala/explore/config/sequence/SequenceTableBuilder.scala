// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.config.sequence

import cats.Eq
import cats.effect.IO
import cats.syntax.all.*
import clue.FetchClient
import crystal.react.View
import crystal.react.hooks.*
import eu.timepit.refined.types.string.NonEmptyString
import explore.components.ui.ExploreStyles
import explore.config.ConfigurationFormats.*
import explore.model.AppContext
import explore.model.reusability.given
import explore.utils.testId
import japgolly.scalajs.react.*
import japgolly.scalajs.react.vdom.html_<^.*
import lucuma.core.enums.GhostResolutionMode
import lucuma.core.enums.GnirsWellDepth
import lucuma.core.enums.Instrument
import lucuma.core.model.Attachment
import lucuma.core.model.sequence.Dataset
import lucuma.core.model.sequence.gmos.GmosNodAndShuffle
import lucuma.react.SizePx
import lucuma.react.resizeDetector.hooks.*
import lucuma.react.syntax.*
import lucuma.react.table.*
import lucuma.schemas.ObservationDB
import lucuma.schemas.model.ExecutionVisits
import lucuma.schemas.model.enums.StepExecutionState
import lucuma.ui.primereact.ToastCtx
import lucuma.ui.reusability.given
import lucuma.ui.sequence.*
import lucuma.ui.sequence.SequenceColumns.*
import lucuma.ui.syntax.all.given
import lucuma.ui.table.*
import lucuma.ui.table.ColumnSize.*
import lucuma.ui.table.hooks.*
import org.typelevel.log4cats.Logger

import scala.collection.immutable.HashSet
import scala.scalajs.LinkingInfo

private type SequenceColumnsType[D] =
  SequenceColumns[D, SequenceIndexedRow[D], SequenceRow[D], Nothing, Nothing, Nothing]
private type ColumnType[D]          =
  ColumnDef[
    Expandable[HeaderOrRow[SequenceHeaderContext[D], SequenceIndexedRow[D]]],
    ?,
    Nothing,
    Nothing,
    Nothing,
    Any,
    Any
  ]

private trait SequenceTableBuilder[S, D: Eq](instrument: Instrument)
    extends SequenceRowBuilder[D]
    with SequenceEditorBuilder[D]:
  private type Props = SequenceTable[S, D]

  private case class TableMeta[D](
    allVisits:                        View[Option[ExecutionVisits]],
    datasetIdsInFlight:               View[HashSet[Dataset.Id]],
    editContexts:                     SequenceEditContexts[D],
    isUserStaffOrAdmin:               Boolean,
    getMaskName:                      Attachment.Id => Option[NonEmptyString],
    override val wavelengthFormat:    SequenceWavelengthFormat,
    override val ghostResolutionMode: Option[GhostResolutionMode],
    override val gnirsWellDepth:      Option[GnirsWellDepth],
    override val gmosNodAndShuffle:   Option[GmosNodAndShuffle]
  ) extends SequenceTableMeta[D]:
    override def maskName(attachmentId: Attachment.Id): Option[NonEmptyString] =
      getMaskName(attachmentId)

  private lazy val ColDef = ColumnDef[SequenceTableRowType].WithTableMeta[TableMeta[D]]

  private val HeaderColumnId: ColumnId   = ColumnId("header")
  private val ExtraRowColumnId: ColumnId = ColumnId("extraRow")

  // Columns to hide for this table.
  protected def hiddenColumnIds: Set[ColumnId] = Set.empty

  private lazy val ColumnSizes: Map[ColumnId, ColumnSize] = Map(
    HeaderColumnId   -> FixedSize(0.toPx),
    ExtraRowColumnId -> FixedSize(0.toPx)
  ) ++ SequenceColumns.BaseColumnSizes(instrument)

  private def columns(columnProfile: SequenceColumnProfile, emptyColumnIds: Set[ColumnId])(using
    FetchClient[IO, ObservationDB],
    ToastCtx[IO],
    Logger[IO]
  ): List[ColDef.Type] =
    val hidden: Set[ColumnId] =
      hiddenColumnIds ++ SequenceColumns.hiddenColumns(columnProfile) ++ emptyColumnIds
    List(
      SequenceColumns
        .headerCell(HeaderColumnId, ColDef)
        .withColumnSize(ColumnSizes(HeaderColumnId)),
      ColDef(
        ExtraRowColumnId,
        header = "",
        cell = cell =>
          cell.table.options.meta.map: meta =>
            cell.row.original.value.toOption
              .map(_.step)
              .collect:
                case step @ SequenceRow.Executed.ExecutedStep(_, _, _, _) =>
                  renderVisitExtraRow(
                    step,
                    showOngoingLabel = true,
                    enableQaEditor =
                      meta.isUserStaffOrAdmin && (step.executionState match // QA editor only in completed steps
                        case StepExecutionState.Completed | StepExecutionState.Stopped => true
                        case _                                                         => false),
                    allVisits = meta.allVisits,
                    datasetIdsInFlight = meta.datasetIdsInFlight
                  )
      ).withColumnSize(ColumnSizes(ExtraRowColumnId))
    ) ++ SequenceColumns(ColDef, _.step.some, _.index.some)(instrument)
      .filterNot(col => hidden.contains(col.id))

  private lazy val DynTableDefs: Map[SequenceKind, DynTable] =
    SequenceKind.values.toList.fproduct { kind =>
      DynTable(
        ColumnSizes,
        SequenceColumns.BaseColumnPriorities(instrument, kind),
        DynTable.ColState(
          resized = ColumnSizing(),
          visibility = ColumnVisibility()
        ),
        collapsibleCols =
          Set(DragHandleColumnId, EditControlsColumnId).filter(_ => instrument.isSequenceEditable)
      )
    }.toMap

  protected[sequence] val component =
    ScalaFnComponent[Props]: props =>
      for
        ctx                           <- useGivenContext(AppContext)
        visitsData                    <- useMemo((props.instrumentVisits, props.currentVisitId)):
                                           visitsSequences(_, none, _)
        resize                        <- useResizeDetector
        given Logger[IO]               = ctx.logger
        given ToastCtx[IO]             = ctx.toastCtx
        editContexts                  <- useEditContexts(
                                           props.isEditEnabled,
                                           props.isExecuting,
                                           props.isEditingAcquisition,
                                           props.isEditingScience,
                                           props.acquisition,
                                           props.science,
                                           props.remoteReplace
                                         )
        dynTable                      <-
          useDynTable(DynTableDefs(props.columnProfile.kind), SizePx(resize.width.orEmpty))
        // Built from the saved sequence, so columns don't come and go while editing.
        savedRows                      = props.buildRows(props.acquisition.get, props.science.get)
        emptyColumnIds                <-
          useMemo((visitsData, savedRows._1, savedRows._2, props.gmosNodAndShuffle.isDefined)):
            (visitsData, acquisition, science, isNodAndShuffle) =>
              SequenceColumns.emptyColumns(
                visitsData.value._1.flatMap(_.stepRows.map(_.step)) ++ acquisition ++ science,
                isNodAndShuffle
              )
        cols                          <- useMemo((props.columnProfile, emptyColumnIds)): (columnProfile, emptyColumnIds) =>
                                           dynTable.setInitialColWidths(
                                             columns(columnProfile, emptyColumnIds)
                                           )
        resolvedAcquisition            = editContexts.acquisition.resolvedSequence
        resolvedScience                = editContexts.science.resolvedSequence
        (acquisitionRows, scienceRows) = props.buildRows(resolvedAcquisition, resolvedScience)
        rows                          <-
          useMemo(
            (visitsData,
             acquisitionRows,
             scienceRows,
             props.currentVisitId,
             props.isEditEnabled,
             editingTypes(editContexts).toList
            )
          ): (visitsData, acquisition, science, currentVisitId, isEditEnabled, editingTypes) =>
            val (visitRows: List[VisitData], nextScienceIndex: StepIndex) = visitsData.value

            // Nothing pending and no visit underway: every step has run. Staff may still add
            // steps, so the "Sequence complete" header offers the science editor's buttons.
            val showSequenceLevelEdit: Boolean =
              isEditEnabled.value && visitRows.nonEmpty && currentVisitId.isEmpty &&
                acquisition.isEmpty && science.isEmpty

            stitchSequence(
              visitRows,
              currentVisitId,
              nextScienceIndex,
              acquisition,
              science,
              showSequenceLevelEdit = showSequenceLevelEdit,
              editingTypes = editingTypes.toSet
            )
        datasetIdsInFlight            <- useStateView(HashSet.empty[Dataset.Id])
        tableState                    <-
          useMemo(dynTable.columnSizing, dynTable.columnVisibility):
            (columnSizing, columnVisibility) =>
              PartialTableState(columnSizing = columnSizing, columnVisibility = columnVisibility)
        table                         <-
          useReactTable:
            TableOptions(
              cols,
              rows,
              enableSorting = false,
              enableColumnResizing = true,
              enableExpanding = true,
              // Otherwise every data change resets the expanded state to the initial one.
              autoResetExpanded = false,
              getRowId = (row, _, _) => getRowId(row),
              getSubRows = (row, _) => row.subRows,
              columnResizeMode = ColumnResizeMode.OnChange,
              initialState = TableState(
                expanded = CurrentExpandedState
              ),
              state = tableState,
              onColumnSizingChange = dynTable.onColumnSizingChangeHandler,
              meta = TableMeta(
                props.visits,
                datasetIdsInFlight,
                editContexts,
                props.isUserStaffOrAdmin,
                props.maskName,
                props.wavelengthUnits.toSequenceWavelengthFormat,
                props.ghostResolutionMode,
                props.gnirsWellDepth,
                props.gmosNodAndShuffle
              )
            )
        _                             <- useEditColumnsCollapse(dynTable, editContexts.isEditing)
        _                             <- // The current visit's runs start expanded.
          useEffectWithDeps(
            currentVisitRowIds(
              visitsData.value._1,
              props.currentVisitId,
              acquisitionRows.nonEmpty
            ).map(_.value)
          ): rowIds =>
            expandNewRows(table, rowIds.map(RowId(_)))
        _                             <- // Runs of past visits start collapsed.
          useEffectWithDeps(props.currentVisitId): currentVisitId =>
            setRowsExpanded(table, pastVisitRunRowIds(visitsData.value._1, currentVisitId), false)
        tableDnd                      <- useSequenceTableDragAndDrop(table, resize.ref)
      yield
        val extraRowMod: TagMod =
          TagMod(
            SequenceStyles.ExtraRowShown,
            resize.width
              .map: w =>
                ^.width := s"${w}px"
              .whenDefined
          )

        tableDnd
          .context:
            PrimeAutoHeightVirtualizedTable(
              table,
              estimateSize = index =>
                table.getRowModel().rows.get(index).map(_.original.value) match
                  case Some(
                        Right(
                          SequenceIndexedRow(SequenceRow.Executed.ExecutedStep(stepRecord = step),
                                             _
                          )
                        )
                      ) =>
                    SequenceRowHeight.withExtraLines(step.datasets.length)
                  case _ =>
                    SequenceRowHeight.Regular,
              overscan = 8,
              // The current sequence headers stick to the top, keeping the edit buttons reachable.
              stickyRowIds = RemainingHeadersRowIds,
              containerRef = tableDnd.containerRef,
              compact = Compact.Very,
              hoverableRows = true,
              celled = true,
              tableMod = SequenceStyles.SequenceTable,
              headerCellMod = _.column.id match
                case id if id == HeaderColumnId       => SequenceStyles.HiddenColTableHeader
                case id if id == ExtraRowColumnId     => SequenceStyles.HiddenColTableHeader
                case id if EditColumnIds.contains(id) => editColumnHeaderCellMod(props.isEditing)
                case _                                => TagMod.empty,
              rowMod = tableDnd.rowMod: (row, _) =>
                row.original.value.fold(
                  _ => ExploreStyles.SequenceRowHeader,
                  stepRow =>
                    val step: SequenceRow[D] = stepRow.step
                    TagMod(
                      testId := "explore-sequence-step",
                      step match
                        case SequenceRow.Executed.ExecutedStep(stepRecord = step)                =>
                          TagMod(
                            SequenceStyles.RowHasExtra |+|
                              ExploreStyles.SequenceRowDone.unless_(
                                step.executionState === StepExecutionState.Ongoing
                              ),
                            ^.height :=
                              s"${SequenceRowHeight.withExtraLines(step.datasets.length).value}px"
                          )
                        case SequenceRow.FutureStep(_, _, firstOf, _, _, _) if firstOf.isDefined =>
                          ExploreStyles.SequenceRowFirstInAtom
                        case _                                                                   => TagMod.empty,
                      if (LinkingInfo.developmentMode)
                        step.id.toOption.map(^.title := _.toString).whenDefined
                      else TagMod.empty
                    )
                ),
              cellMod = tableDnd.cellMod: (cell, _) =>
                cell.row.original.value match
                  case Left(_)        => // Header
                    cell.column.id match
                      case id if id == HeaderColumnId =>
                        TagMod(^.colSpan := table.getVisibleLeafColumns().length)
                      case _                          => ^.display.none
                  case Right(stepRow) =>
                    cell.column.id match
                      case id if id == DragHandleColumnId   =>
                        TagMod(^.paddingLeft := "0", ^.paddingRight := "0")
                      case id if id == EditControlsColumnId =>
                        TagMod(^.paddingLeft := "0", ^.paddingRight := "0")
                      case id if id == ExtraRowColumnId     =>
                        stepRow.step match // Extra row is shown in a selected row or in an executed step row.
                          case SequenceRow.Executed.ExecutedStep(_, _, _, _) => extraRowMod
                          case _                                             => TagMod.empty
                      case _                                =>
                        TagMod.empty
            )
