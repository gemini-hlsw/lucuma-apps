// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package observe.ui.model

import japgolly.scalajs.react.Callback
import japgolly.scalajs.react.extra.router.SetRouteVia
import observe.ui.model.enums.AppTab

case class AppRouter(pageUrl: AppTab => String, setPageVia: (AppTab, SetRouteVia) => Callback):
  def pushPage(appTab: AppTab): Callback = setPageVia(appTab, SetRouteVia.HistoryPush)

  def replacePage(appTab: AppTab): Callback = setPageVia(appTab, SetRouteVia.HistoryReplace)
