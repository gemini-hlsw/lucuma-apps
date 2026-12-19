// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.tabs

import cats.data.NonEmptySet
import cats.syntax.all.*
import explore.components.SimpleTile
import explore.components.Tile
import explore.components.TileContents
import explore.components.TileController
import explore.components.ui.ExploreStyles
import explore.model.Group
import explore.model.GroupEditTileIds
import explore.model.GroupList
import explore.model.Observation
import explore.model.ObservationList
import explore.model.enums.GridLayoutSection
import explore.model.enums.GroupWarning
import explore.model.layout.LayoutsMap
import japgolly.scalajs.react.*
import japgolly.scalajs.react.vdom.html_<^.*
import lucuma.core.enums.Site
import lucuma.core.model.*
import lucuma.react.common.*
import lucuma.react.resizeDetector.UseResizeDetectorReturn
import lucuma.ui.undo.UndoSetter

case class ObsGroupTiles(
  userId:         Option[User.Id],
  programId:      Program.Id,
  group:          UndoSetter[Group],
  groupWarnings:  Option[NonEmptySet[GroupWarning]],
  children:       List[Either[Observation, Group]],
  observations:   ObservationList,
  groups:         GroupList,
  site:           Option[Site],
  childCount:     Int,
  hasSubgroups:   Boolean,
  resize:         UseResizeDetectorReturn,
  defaultLayouts: LayoutsMap,
  layouts:        LayoutsMap,
  readonly:       Boolean,
  backButton:     VdomNode
) extends ReactFnProps(ObsGroupTiles)

object ObsGroupTiles
    extends ReactFnComponent[ObsGroupTiles](props =>
      val editTile: Tile[?] =
        SimpleTile(
          GroupEditTileIds.GroupEditId.id,
          s"${
              if props.group.get.system then props.group.get.name.foldMap(_.value)
              else if props.group.get.isAnd then "AND"
              else "OR"
            } Group",
          props.backButton.some,
          tileTitleClass = ExploreStyles.GroupEditTitle
        )(_ =>
          TileContents(
            title = GroupEditTitle(props.group, props.childCount),
            body = GroupEditBody(
              props.group,
              props.groupWarnings,
              props.childCount,
              props.hasSubgroups,
              props.group.get.system || props.readonly,
              GroupPanel.Elements(props.programId, props.observations, props.groups)
            )
              .withKey(props.group.get.id.toString)
              .toUnmounted
          )
        )

      // A deleted group has no progress, and no Progress tile.
      val progressTile: Option[Tile[?]] =
        props.group.get.progress.map: progress =>
          SimpleTile(GroupEditTileIds.GroupProgressId.id, "Progress")(_ =>
            TileContents(
              title = GroupProgressTitle(props.group.get),
              body = GroupProgressBody(
                props.group.get,
                progress,
                props.children,
                props.site,
                props.programId,
                props.observations,
                props.groups,
                !(props.readonly || props.group.get.system)
              )
                .withKey(props.group.get.id.toString)
                .toUnmounted
            )
          )

      TileController(
        props.userId,
        props.resize.width.orEmpty,
        props.defaultLayouts,
        props.layouts,
        editTile :: progressTile.toList,
        GridLayoutSection.GroupEditLayout,
        props.backButton.some
      )
    )
