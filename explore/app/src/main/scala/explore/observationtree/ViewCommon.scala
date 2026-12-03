// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.observationtree

import cats.effect.IO
import cats.syntax.all.*
import explore.Icons
import explore.components.ui.ExploreStyles
import explore.model.AppContext
import explore.model.DismissedWarnings
import explore.model.ObsIdSet
import explore.model.ObsIdSetEditInfo
import explore.model.Observation
import explore.model.ObservationList
import explore.services.OdbObservationApi
import japgolly.scalajs.react.*
import japgolly.scalajs.react.vdom.TagMod
import japgolly.scalajs.react.vdom.html_<^.*
import lucuma.core.enums.ScienceBand
import lucuma.core.model.Program
import lucuma.react.pragmaticdnd.*
import lucuma.react.primereact.Message
import lucuma.ui.primereact.*
import lucuma.ui.syntax.all.given
import lucuma.ui.undo.UndoSetter

import scala.collection.immutable.SortedSet

trait ViewCommon {
  def programId: Program.Id
  def focusedObsSet: Option[ObsIdSet]
  def allocatedScienceBands: SortedSet[ScienceBand]
  def dismissedWarnings: DismissedWarnings
  def readonly: Boolean

  def renderObsBadge(
    obs:               Observation,
    layout:            ObsBadge.Layout,
    highlightSelected: Boolean = true,
    forceHighlight:    Boolean = false, // if true, overrides highlightSelected
    onDelete:          Callback = Callback.empty,
    onClone:           Option[Callback] = none,
    hasBlindOffset:    Boolean = false
  ): TagMod =
    ObsBadge(
      obs,
      layout,
      selected = forceHighlight || (highlightSelected && focusedObsSet.exists(_.contains(obs.id))),
      readonly = readonly,
      deleteCB = onDelete,
      cloneCB = onClone,
      allocatedScienceBands = allocatedScienceBands,
      dismissedWarnings = dismissedWarnings,
      programId = programId,
      hasBlindOffset = hasBlindOffset
    )

  def renderObsBadgeItem(
    layout:            ObsBadge.Layout,
    selectable:        Boolean,
    onSelect:          Observation.Id => Callback,
    onDelete:          Callback,
    onClone:           Option[Callback] = none,
    highlightSelected: Boolean = true,
    forceHighlight:    Boolean = false,
    linkToObsTab:      Boolean = false,
    onCtrlClick:       Observation.Id => Callback = _ => Callback.empty,
    hasBlindOffset:    Boolean = false,
    dragged:           Boolean = false,
    ctx:               AppContext[IO]
  )(
    obs:               Observation
  ): TagMod =
    // Drag handlers are registered once on mount, so the key covers everything they capture.
    val key: String = s"${obs.id}-$readonly"
    // Hidden, not unmounted: removing the source element would end the native drag.
    <.div(ExploreStyles.ObsTreeItem, ExploreStyles.ObsTreeItemDragged.when(dragged), ^.key := key)(
      <.div(
        (^.onClick ==> { (e: ReactMouseEvent) =>
          e.preventDefaultCB *> e.stopPropagationCB >>
            (if (e.ctrlKey || e.metaKey)
               onCtrlClick(obs.id)
             else onSelect(obs.id))
        }).when(selectable),
        (^.onDoubleClick ==> { (e: ReactEvent) =>
          e.preventDefaultCB *> e.stopPropagationCB >> focusObs(programId, obs.id.some, ctx)
        }).when(linkToObsTab)
      )(
        <.span(
          renderObsBadge(
            obs,
            layout,
            highlightSelected,
            forceHighlight,
            onDelete,
            onClone,
            hasBlindOffset
          )
        )
      ).draggable[Observation.Id, ObsIdSet](
        canDrag = _ => !readonly,
        getInitialData = _ => Data(obs.id)
      ).withKey(key)
    )

  /** The dragged observation, or the whole selection when the observation is part of it. */
  def draggedObsIds(obsId: Observation.Id): ObsIdSet =
    focusedObsSet.filter(_.contains(obsId)).getOrElse(ObsIdSet.one(obsId))

  /**
   * Drag preview: the `blocked` message over the dragged observations when there is one, the badge
   * of a single observation, or a list when a selection is dragged.
   */
  def renderDragPreview(
    obsId:        Observation.Id,
    observations: ObservationList,
    layout:       ObsBadge.Layout,
    blocked:      ObsIdSetEditInfo => Option[String]
  ): VdomNode =
    val obsIds: ObsIdSet           = draggedObsIds(obsId)
    val editInfo: ObsIdSetEditInfo = ObsIdSetEditInfo.fromObservationList(obsIds, observations)
    val rows: TagMod               =
      obsIds.toList.toTagMod(using
        id =>
          <.div(ExploreStyles.ObsDragPreviewRow)(
            <.span(ExploreStyles.ObsDragPreviewId, id.show),
            observations.get(id).map(obs => <.span(obs.title))
          )
      )
    val content: TagMod            =
      (blocked(editInfo), obsIds.single) match
        case (Some(text), _)      =>
          <.div(ExploreStyles.ObsDragPreviewList)(
            Message(text = text, severity = Message.Severity.Error, icon = Icons.ErrorIcon),
            rows
          )
        case (None, Some(single)) =>
          observations
            .get(single)
            .fold[TagMod](<.span("ERROR")): obs =>
              renderObsBadge(obs, layout, hasBlindOffset = obs.hasBlindOffset)
        case (None, None)         =>
          <.div(ExploreStyles.ObsDragPreviewList)(
            <.div(ExploreStyles.ObsDragPreviewCount, s"${obsIds.size} observations"),
            rows
          )

    <.div(ExploreStyles.ObsDragPreview)(content)

  def getListStyle(isDragging: Boolean): TagMod =
    ExploreStyles.DraggingOver.when(isDragging)

  def undoableDeleteObs(
    obsIds:       ObsIdSet,
    observations: UndoSetter[ObservationList],
    afterDelete:  Callback
  )(using
    OdbObservationApi[IO],
    ToastCtx[IO]
  ): Callback =
    ObsActions
      .obsExistence(obsIds.toList, postMessage = ToastCtx[IO].showToast(_))
      .set(observations)(obsIds.toList.map(_ => none))
      .flatMap(_ => afterDelete)
}
