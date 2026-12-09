// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.attachments

import cats.Order.*
import cats.effect.IO
import cats.syntax.all.*
import crystal.Pot
import crystal.react.*
import crystal.react.hooks.*
import crystal.react.reuse.*
import crystal.syntax.*
import eu.timepit.refined.types.numeric.NonNegLong
import eu.timepit.refined.types.string.NonEmptyString
import explore.EditableLabel
import explore.Icons
import explore.components.*
import explore.components.ui.ExploreStyles
import explore.model.AppContext
import explore.model.AppRouter
import explore.model.Attachment
import explore.model.AttachmentList
import explore.model.Focused
import explore.model.ObsAttachmentAssignmentMap
import explore.model.Observation
import explore.model.ObservationList
import explore.model.OverviewTabTileIds
import explore.model.TargetAttachmentAssignmentMap
import explore.model.display.given
import explore.model.enums.AppTab
import explore.model.syntax.all.*
import explore.observationtree.focusObs
import explore.services.OdbProgramApi
import explore.syntax.ui.*
import explore.utils.*
import fs2.dom
import japgolly.scalajs.react.*
import japgolly.scalajs.react.vdom.html_<^.*
import lucuma.core.enums.AttachmentPurpose
import lucuma.core.enums.AttachmentType
import lucuma.core.enums.Instrument
import lucuma.core.geom.flamingos2.flamingos2SlitWidthPixels
import lucuma.core.math.Angle
import lucuma.core.model.Program
import lucuma.core.model.Target
import lucuma.core.util.Enumerated
import lucuma.core.util.Timestamp
import lucuma.core.util.time.format.GppDateFormatter
import lucuma.react.common.style.Css
import lucuma.react.floatingui.Placement
import lucuma.react.floatingui.syntax.*
import lucuma.react.primereact.ConfirmPopup
import lucuma.react.primereact.Dialog
import lucuma.react.syntax.*
import lucuma.react.table.*
import lucuma.refined.*
import lucuma.ui.primereact.CheckboxView
import lucuma.ui.primereact.EnumDropdownView
import lucuma.ui.primereact.ToastCtx
import lucuma.ui.primereact.given
import lucuma.ui.react.given
import lucuma.ui.reusability.given
import lucuma.ui.sso.UserVault
import lucuma.ui.syntax.effect.*
import lucuma.ui.table.*
import lucuma.ui.utils.*
import org.scalajs.dom.File as DomFile
import org.typelevel.log4cats.Logger

import scala.collection.immutable.SortedSet

final case class AttachmentsTile(
  programId:                   Program.Id,
  userVault:                   UserVault,
  obsAttachmentAssignments:    ObsAttachmentAssignmentMap,
  targetAttachmentAssignments: TargetAttachmentAssignmentMap,
  attachments:                 View[AttachmentList],
  obsList:                     ObservationList,
  targetObservations:          Map[Target.Id, SortedSet[Observation.Id]],
  showObsAttachments:          Boolean,
  readonly:                    Boolean
) extends Tile[AttachmentsTile](
      id = OverviewTabTileIds.AttachmentsId.id,
      title = s"Attachments (${AttachmentsTileHelpers.count(attachments, showObsAttachments)})",
      autoHeight = true,
      autoHeightMinRows = 4
    )(AttachmentsTile)

object AttachmentsTileHelpers {
  def includedPurposes(showObsAttachments: Boolean) =
    if (showObsAttachments)
      Set(AttachmentPurpose.Observation, AttachmentPurpose.Target)
    else Set(AttachmentPurpose.Target)

  def count(attachments: View[AttachmentList], showObsAttachments: Boolean) =
    val included = includedPurposes(showObsAttachments)
    attachments.get.count(_._2.isForPurposes(included))
}

object AttachmentsTile
    extends TileComponent[AttachmentsTile]({ (props, _) =>
      import ObsAttachmentUtils.*

      case class TableMeta(
        client:             OdbRestClient[IO],
        obsAssignments:     ObsAttachmentAssignmentMap,
        targetAssignments:  TargetAttachmentAssignmentMap,
        obsList:            ObservationList,
        targetObservations: Map[Target.Id, SortedSet[Observation.Id]],
        urlMap:             UrlMap,
        readOnly:           Boolean,
        isStaffOrAdmin:     Boolean
      ):
        def getObsAssignments(aid: Attachment.Id): SortedSet[Observation.Id] =
          obsAssignments.get(aid).orEmpty

        def getTargetAssignments(aid: Attachment.Id): SortedSet[Target.Id] =
          targetAssignments.get(aid).orEmpty

        def isAssignedToCompletedObs(aid: Attachment.Id): Boolean =
          val targetIds                         = getTargetAssignments(aid)
          val obsIds: SortedSet[Observation.Id] =
            getObsAssignments(aid) ++ targetIds.flatMap(tid => targetObservations.get(tid).orEmpty)
          obsIds.exists(oid => obsList.get(oid).exists(_.isCompleted))

      val ColDef = ColumnDef[View[Attachment]].WithTableMeta[TableMeta]

      def updateAttachment(
        attachments: View[AttachmentList],
        client:      OdbRestClient[IO],
        att:         Attachment,
        files:       List[DomFile]
      )(using ToastCtx[IO]): IO[Unit] =
        files.headOption
          .map(f =>
            checkFileSize(f) {
              val name = NonEmptyString.unsafeFrom(f.name)
              client
                .updateAttachment(
                  att.id,
                  name,
                  att.description,
                  dom.readReadableStream(IO(f.stream()))
                ) *>
                IO.now()
                  .flatMap { now =>
                    attachments
                      .mod(
                        _.updatedWith(att.id)(
                          _.map(
                            _.copy(
                              fileName = name,
                              updatedAt = Timestamp.unsafeFromInstantTruncated(now),
                              checked = false
                            )
                          )
                        )
                      )
                      .toAsync
                  }
                  .toastErrors
            }
          )
          .orEmpty

      def deleteAttachment(
        attachments: View[AttachmentList],
        client:      OdbRestClient[IO],
        aid:         Attachment.Id
      )(using ToastCtx[IO]): IO[Unit] =
        attachments.mod(_.removed(aid)).toAsync *>
          client.deleteAttachment(aid).toastErrors

      def deletePrompt(
        attachments: View[AttachmentList],
        client:      OdbRestClient[IO],
        att:         Attachment,
        obsIds:      SortedSet[Observation.Id],
        targetIds:   SortedSet[Target.Id]
      )(
        e:           ReactMouseEvent
      )(using Logger[IO], ToastCtx[IO]): Callback =
        // will only be assigned to obs or targets, not both
        val msg =
          if (obsIds.nonEmpty) s"It is assigned to ${obsIds.size} observations. "
          else if (targetIds.nonEmpty) s"It is assigned to ${targetIds.size} targets. "
          else ""
        ConfirmPopup
          .confirmPopup(
            e.currentTarget.domAsHtml,
            s"Delete attachment? ${msg}This action is not undoable.",
            acceptLabel = "Delete",
            rejectLabel = "Cancel",
            accept = deleteAttachment(attachments, client, att.id).runAsync
          )
          .show

      def columns(
        props:  AttachmentsTile,
        action: View[Action]
      )(using
        router: AppRouter,
        odbApi: OdbProgramApi[IO]
      )(using
        ToastCtx[IO],
        Logger[IO]
      ): List[ColumnDef[View[Attachment], ?, TableMeta, Nothing, Nothing, ?, ?]] = {
        def column[V](
          id:       ColumnId,
          accessor: Attachment => V
        ): ColumnDef.Single.WithTableMeta[View[Attachment], V, TableMeta] =
          ColDef(id, v => accessor(v.get), columnNames(id))

        def goToObs(obsId: Observation.Id): Callback =
          focusObs(props.programId, obsId.some)

        def obsUrl(obsId: Observation.Id): String =
          router.pageUrl((AppTab.Observations, props.programId, Focused.singleObs(obsId)).some)

        def goToTarget(targetId: Target.Id): Callback =
          router.pushPage((AppTab.Targets, props.programId, Focused.target(targetId)).some)

        def targetUrl(targetId: Target.Id): String =
          router.pageUrl((AppTab.Targets, props.programId, Focused.target(targetId)).some)

        List(
          column(ActionsColumnId, identity)
            .withCell: cell =>
              cell.table.options.meta.map: meta =>
                val thisAtt: Attachment = cell.value
                val id: Attachment.Id   = thisAtt.id

                def onUpdateFileSelected(e: ReactEventFromInput): Callback =
                  val files = e.target.files.toList
                  (Callback(e.target.value = null) *>
                    updateAttachment(props.attachments, meta.client, thisAtt, files)
                      .switching(action.async, Action.Replace, Action.None)
                      .runAsync)
                    .when_(files.nonEmpty)

                val targetAssignments                = meta.targetAssignments.get(id).orEmpty
                val isAssignedToCompletedObservation = meta.isAssignedToCompletedObs(id)

                val (canDelete, deleteTooltip) =
                  if isAssignedToCompletedObservation
                  then
                    (false,
                     "Attachment is assigned to a completed observation and cannot be deleted"
                    )
                  else if targetAssignments.nonEmpty
                  then
                    (false, "Attachment must be removed from all targets before it can be deleted")
                  else (true, "Delete attachment")

                val (canReplace, replaceTooltip) =
                  if isAssignedToCompletedObservation
                  then
                    (
                      false,
                      "Attachment is assigned to a completed observation and cannot be replaced."
                    )
                  else (true, "Upload replacement file")

                <.div(
                  // The upload "button" needs to be a label. In order to make
                  // the styling consistent they're all labels.
                  <.span( // need to wrap it in a span show tooltip shows even when "disabled"
                    <.label(
                      tableLabelButtonClasses |+|
                        Css("p-disabled").unless_(canDelete),
                      Icons.Trash,
                      ^.onClick ==> { e =>
                        if canDelete then
                          deletePrompt(
                            props.attachments,
                            meta.client,
                            thisAtt,
                            meta.getObsAssignments(id),
                            targetAssignments
                          )(e)
                        else Callback.empty
                      }
                    )
                  ).withTooltip(deleteTooltip).unless(meta.readOnly),
                  <.span( // need to wrap it in a span show tooltip shows even when "disabled"
                    <.label(
                      tableLabelButtonClasses |+|
                        Css("p-disabled").unless_(canReplace),
                      ^.htmlFor  := s"attachment-replace-$id",
                      Icons.FileArrowUp
                    ),
                    <.input(
                      ExploreStyles.FileUpload,
                      ^.tpe      := "file",
                      ^.onChange ==> onUpdateFileSelected,
                      ^.id       := s"attachment-replace-$id",
                      ^.name     := "file",
                      ^.accept   := thisAtt.attachmentType.accept,
                      ^.disabled := !canReplace
                    )
                  ).withTooltip(replaceTooltip, Placement.Right).unless(meta.readOnly),
                  meta.urlMap
                    .get(thisAtt.toMapKey)
                    .foldMap:
                      case Pot.Ready(url) =>
                        <.a(Icons.FileArrowDown, ^.href := url, tableLabelButtonClasses)
                          .withTooltip("Download File")
                      case Pot.Pending    => <.span(Icons.Spinner.withSpin(true))
                      case Pot.Error(t)   =>
                        <.span(Icons.ExclamationTriangle).withTooltip(t.getMessage)
                )
            .withEnableSorting(false),
          column(FileNameColumnId, Attachment.fileName.get)
            .withCell(_.value.value)
            .sortableBy(_.value.toUpperCase),
          // For parsed MOS masks the type is qualified by the instrument and average slit width.
          column(
            AttachmentTypeColumnId,
            a =>
              // F2 slit widths are chosen in pixels, so show those too.
              val width =
                a.maskSlitWidth.foldMap: w =>
                  val arcsec = f", ${Angle.signedDecimalArcseconds.get(w)}%.2f″"
                  if a.maskInstrument.contains(Instrument.Flamingos2) then
                    arcsec + f" / ${flamingos2SlitWidthPixels(w).value}%.1f px"
                  else arcsec
              a.attachmentType.shortName + a.maskInstrument.foldMap(i => s" (${i.shortName}$width)")
          ).withSize(250.toPx),
          column(SizeColumnId, Attachment.fileSize.get)
            .withCell(cell =>
              // The fileSize will always be > 0, the api should be changed to reflect this
              NonNegLong.from(cell.value).toOption.map(_.toHumanReadableByteCount).orEmpty
            ),
          column(LastUpdateColumnId, Attachment.updatedAt.get)
            .withCell(cell => GppDateFormatter.format(cell.value.toLocalDateTime)),
          column(AssignmentsColumnId, identity)
            .withCell: cell =>
              cell.table.options.meta.map: meta =>
                val att = cell.value
                val id  = att.id
                att.attachmentType.purpose match
                  case AttachmentPurpose.Observation =>
                    <.span(
                      meta
                        .getObsAssignments(id)
                        .toList
                        .map(obsId =>
                          <.a(
                            ^.href := obsUrl(obsId),
                            ^.onClick ==> (_.preventDefaultCB >> goToObs(obsId)),
                            obsId.toString
                          )
                        )
                        .mkReactFragment(", ")
                    )
                  case AttachmentPurpose.Target      =>
                    <.span(
                      meta
                        .getTargetAssignments(id)
                        .toList
                        .map(targetId =>
                          <.a(
                            ^.href := targetUrl(targetId),
                            ^.onClick ==> (_.preventDefaultCB >> goToTarget(targetId)),
                            targetId.toString
                          )
                        )
                        .mkReactFragment(", ")
                    )
                  case AttachmentPurpose.Proposal    => EmptyVdom
            .withEnableSorting(false),
          ColDef(
            DescriptionColumnId,
            _.withOnMod(oa =>
              odbApi
                .updateAttachmentDescription(oa.id, oa.description)
                .runAsync
            ).zoom(Attachment.description),
            columnNames(DescriptionColumnId),
            cell =>
              cell.table.options.meta.map: meta =>
                EditableLabel.fromView(
                  value = cell.value,
                  addButtonLabel = ("Add description": VdomNode).reuseAlways,
                  textClass = ExploreStyles.AttachmentName,
                  inputClass = ExploreStyles.AttachmentNameInput,
                  editButtonTooltip = "Edit description".some,
                  deleteButtonTooltip = "Delete description".some,
                  okButtonTooltip = "Accept".some,
                  discardButtonTooltip = "Discard".some,
                  readonly = meta.readOnly
                )
          )
            .sortableBy(_.get.map(_.value.toUpperCase).orEmpty),
          ColDef(
            CheckedColumnId,
            identity,
            columnNames(CheckedColumnId),
            cell =>
              cell.table.options.meta.map: meta =>
                CheckboxView(
                  id = NonEmptyString.unsafeFrom(s"checked-${cell.value.get.id}"),
                  value = cell.value
                    .withOnMod(oa =>
                      odbApi
                        .updateAttachmentChecked(oa.id, oa.checked)
                        .runAsync
                    )
                    .zoom(Attachment.checked),
                  label = "",
                  disabled = meta.readOnly || !meta.isStaffOrAdmin
                )
          ).sortableBy(_.get.checked).withSize(80.toPx)
        )
      }

      for {
        ctx           <- useGivenContext(AppContext)
        action        <- useStateView(Action.None)
        client        <- useMemo(props.userVault.token): token =>
                           OdbRestClient[IO](ctx.odbRestURI, token)
        excludedTypes <-
          useMemo(props.showObsAttachments): showObsAttachments =>
            if (showObsAttachments)
              Enumerated[AttachmentType]
                .notForPurposes(AttachmentPurpose.Target, AttachmentPurpose.Observation)
                .toSet
            else Enumerated[AttachmentType].notForPurposes(AttachmentPurpose.Target).toSet
        newAttType    <- useStateView:
                           Enumerated[AttachmentType].without(excludedTypes).head
        _             <- useEffectWithDeps(excludedTypes): excluded =>
                           if (excluded.contains(newAttType.get))
                             newAttType.set(Enumerated[AttachmentType].without(excluded).head)
                           else Callback.empty
        columns       <- useMemo(())(_ => columns(props, action))
        rows          <- useMemo((props.showObsAttachments, props.attachments.reuseByValue)):
                           (showObsAttachments, attachments) =>
                             val included = AttachmentsTileHelpers.includedPurposes(showObsAttachments)
                             attachments.value.toListOfViews
                               .map(_._2)
                               .filter(_.get.isForPurposes(included))
        urlMap        <- useStateView[UrlMap](Map.empty)
        _             <- useEffectWithDeps(rows): attachments =>
                           val allCurrentKeys = attachments.value.map(_.get.toMapKey).toSet
                           val newOas         = allCurrentKeys.filter(key => !urlMap.get.contains(key)).toList

                           val updateUrlMap =
                             urlMap.mod { umap =>
                               val filteredMap = umap.filter((k, _) => allCurrentKeys.contains(k))
                               newOas.foldRight(filteredMap)((key, m) => m.updated(key, pending))
                             }.toAsync
                           val getUrls      =
                             newOas.traverse_(key => getAttachmentUrl(client, key, urlMap))

                           updateUrlMap *> getUrls
        table         <- useReactTable:
                           TableOptions(
                             columns,
                             rows,
                             getRowId = (row, _, _) => RowId(row.get.id.toString),
                             meta = TableMeta(
                               client,
                               props.obsAttachmentAssignments,
                               props.targetAttachmentAssignments,
                               props.obsList,
                               props.targetObservations,
                               urlMap.get,
                               props.readonly,
                               props.userVault.isStaffOrAdmin
                             )
                           )

      } yield {
        val title =
          if (props.readonly) EmptyVdom
          else
            <.div(
              ExploreStyles.TableSelectionToolbar,
              EnumDropdownView(
                id = "attachment-type".refined,
                value = newAttType,
                exclude = excludedTypes,
                clazz = ExploreStyles.FlatFormField |+| ExploreStyles.AttachmentsTableTypeSelect
              ),
              <.label(
                LabelButtonClasses,
                ^.htmlFor := "attachment-upload",
                Icons.FileArrowUp
              ).withTooltip(
                tooltip = s"Upload new ${newAttType.get.shortName} attachment",
                placement = Placement.Right
              ),
              <.input(
                ExploreStyles.FileUpload,
                ^.tpe    := "file",
                ^.onChange ==> onInsertFileSelected(
                  props.programId,
                  props.attachments,
                  newAttType.get,
                  client,
                  action
                ),
                ^.id     := "attachment-upload",
                ^.name   := "file",
                ^.accept := newAttType.get.accept
              )
            )

        val body =
          React.Fragment(
            PrimeTable(
              table,
              striped = true,
              compact = Compact.Very,
              emptyMessage = <.div("No observation attachments uploaded"),
              tableMod = ExploreStyles.AttachmentsTable
            ),
            ConfirmPopup(),
            Dialog(
              onHide = Callback.empty,
              visible = action.get != Action.None,
              header = action.get.msg,
              blockScroll = true,
              modal = true,
              dismissableMask = false,
              closable = false,
              closeOnEscape = false,
              showHeader = true
            )("Please wait...")
          )

        TileContents(title, body)
      }
    })
