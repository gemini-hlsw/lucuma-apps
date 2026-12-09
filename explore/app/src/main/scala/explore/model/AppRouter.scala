// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.model

import cats.syntax.all.*
import explore.model.enums.AppTab
import japgolly.scalajs.react.*
import japgolly.scalajs.react.extra.router.SetRouteVia
import japgolly.scalajs.react.vdom.html_<^.*
import lucuma.core.model.Observation
import lucuma.core.model.Program

case class AppRouter(
  pageUrl:    Option[(AppTab, Program.Id, Focused)] => String,
  setPageVia: (Option[(AppTab, Program.Id, Focused)], SetRouteVia) => Callback
):
  def pushPage(location: Option[(AppTab, Program.Id, Focused)]): Callback =
    setPageVia(location, SetRouteVia.HistoryPush)

  def replacePage(location: Option[(AppTab, Program.Id, Focused)]): Callback =
    setPageVia(location, SetRouteVia.HistoryReplace)

  def routingLink(
    location: Option[(AppTab, Program.Id, Focused)],
    contents: VdomNode,
    via:      SetRouteVia = SetRouteVia.HistoryPush
  ): VdomNode =
    <.a(
      ^.href := pageUrl(location),
      ^.onClick ==> (e =>
        e.preventDefaultCB >> e.stopPropagationCB >>
          setPageVia(location, via)
      )
    )(contents)

  def obsIdRoutingLink(
    programId: Program.Id,
    obsId:     Observation.Id,
    contents:  Option[VdomNode] = None
  ): VdomNode =
    val finalContents: VdomNode = contents.getOrElse(obsId.show)
    routingLink((AppTab.Observations, programId, Focused.singleObs(obsId)).some, finalContents)
