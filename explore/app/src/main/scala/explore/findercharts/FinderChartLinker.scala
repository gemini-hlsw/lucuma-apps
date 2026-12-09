// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.findercharts

import cats.Order.*
import cats.effect.IO
import cats.syntax.all.*
import crystal.react.*
import crystal.react.hooks.*
import crystal.react.reuse.*
import explore.Icons
import explore.attachments.Action
import explore.attachments.ObsAttachmentUtils
import explore.components.ui.ExploreStyles
import explore.model.AppContext
import explore.model.Attachment
import explore.model.AttachmentList
import explore.model.syntax.all.*
import explore.utils.OdbRestClient
import japgolly.scalajs.react.*
import japgolly.scalajs.react.vdom.html_<^.*
import lucuma.core.model.Program
import lucuma.react.common.ReactFnProps
import lucuma.react.primereact.Checkbox
import lucuma.react.primereact.Divider
import lucuma.react.syntax.*
import lucuma.react.table.*
import lucuma.ui.reusability.given
import lucuma.ui.syntax.all.given
import lucuma.ui.table.*
import org.scalajs.dom.*

import scala.collection.immutable.SortedSet

case class FinderChartLinker(
  programId:     Program.Id,
  client:        OdbRestClient[IO],
  selected:      View[Option[Attachment.Id]],
  attachmentIds: View[SortedSet[Attachment.Id]],
  attachments:   AttachmentList
) extends ReactFnProps[FinderChartLinker](FinderChartLinker.component)

object FinderChartLinker extends ObsAttachmentUtils with FinderChartsAttachmentUtils:
  private type Props = FinderChartLinker

  private case class TableMeta(
    selected:      View[Option[Attachment.Id]],
    attachmentIds: View[SortedSet[Attachment.Id]]
  )

  private val ColDef = ColumnDef[Attachment].WithTableMeta[TableMeta]

  private val component =
    ScalaFnComponent[Props]: props =>
      for
        _      <- useGivenContext(AppContext)
        action <- useStateView(Action.None)
        cols   <- useMemo(()): _ =>
                    def column[V](
                      id:       ColumnId,
                      accessor: Attachment => V
                    ): ColumnDef.Single.WithTableMeta[Attachment, V, TableMeta] =
                      ColDef(id, v => accessor(v), columnNames(id))

                    List(
                      column(AttIdColumnId, _.id)
                        .withCell: cell =>
                          cell.table.options.meta
                            .map: meta =>
                              Checkbox(
                                meta.attachmentIds.get.contains(cell.value),
                                onChangeE = { (e: Boolean, ev: ReactEventFrom[Element]) =>
                                  (for {
                                    _ <- ev.preventDefaultCB *> ev.stopPropagationCB
                                    _ <- action.set(Action.Unlink)
                                    _ <- meta.attachmentIds.mod(_ - cell.value).unless_(e)
                                    _ <- meta.selected
                                           .set(none)
                                           .when_(e && meta.selected.get.contains(cell.value))
                                    // We need to delay setting the selection because the newly added chart
                                    // Is not yet on the obs attachment ids
                                    // It is a bit dirty but we can't reach the table from here to set the selection
                                    _ <-
                                      meta.selected
                                        .set(Option(cell.value))
                                        .delayMs(200)
                                        .toCallback
                                        .when_(e)
                                    _ <- meta.attachmentIds.mod(_ + cell.value).when_(e)
                                  } yield ()).finallyRun(action.set(Action.None))
                                }
                              )
                        .withEnableSorting(false)
                        .withMaxSize(40.toPx),
                      column(FileNameColumnId, Attachment.fileName.get)
                        .withCell(r => <.div(ExploreStyles.FinderChartsFileName, r.value.value))
                        .sortableBy(_.value.toUpperCase)
                    )
        // Rows
        rows   <- useMemo((props.attachmentIds.reuseByValue, props.attachments)): (_, attachments) =>
                    attachments.finderList
        table  <- useReactTable:
                    TableOptions(
                      cols,
                      rows,
                      enableRowSelection = true,
                      getRowId = (row, _, _) => RowId(row.id.show),
                      meta = TableMeta(props.selected, props.attachmentIds)
                    )
        _      <- useEffectWithDeps(props.selected.reuseByValue): _ =>
                    val selection =
                      props.selected.get
                        .map(id => Map[RowId, Boolean](RowId(id.show) -> true))
                        .getOrElse(Map.empty)
                    table.setRowSelection(RowSelection(selection))
      yield <.div(
        ExploreStyles.FinderChartsAttachments,
        ^.onClick ==> { e =>
          e.stopPropagationCB
        },
        <.span(
          Icons.Files,
          "Available charts"
        ),
        Divider(),
        PrimeAutoHeightVirtualizedTable(
          table,
          _ => 32.toPx,
          striped = true,
          compact = Compact.Very,
          emptyMessage = <.div("No charts"),
          headerMod = ExploreStyles.FinderChartsTableHeader,
          tableMod =
            ExploreStyles.FinderChartsTable |+| ExploreStyles.ExploreSelectableTable |+| ExploreStyles.ExploreTable |+| ExploreStyles.FinderChartsTableDisabled
              .unless_(action.get === Action.None),
          rowMod = rowTagMod: row =>
            TagMod(
              ExploreStyles.TableRowSelected.when_(row.getIsSelected()),
              ^.onClick ==> { e =>
                val selectedId =
                  Attachment.Id.parse(row.id.value).filter(props.attachmentIds.get.contains)
                for {
                  _ <- e.preventDefaultCB *> e.stopPropagationCB
                  _ <- props.selected.set(selectedId)
                  _ <- table.toggleAllRowsSelected(false)
                  _ <- row.toggleSelected()
                } yield ()
              }
            )
        )
      )
