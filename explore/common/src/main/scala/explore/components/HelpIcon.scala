// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.components

import cats.syntax.all.*
import explore.HelpContext
import explore.Icons
import explore.components.ui.ExploreStyles
import explore.model.Help
import japgolly.scalajs.react.*
import japgolly.scalajs.react.vdom.html_<^.*
import lucuma.react.common.Css
import lucuma.react.common.ReactFnProps
import lucuma.ui.syntax.all.given

import scala.scalajs.js

case class HelpIcon(id: Help.Id, clazz: js.UndefOr[Css] = js.undefined)
    extends ReactFnProps[HelpIcon](HelpIcon.component)

object HelpIcon:
  type Props = HelpIcon

  val component = ScalaFnComponent
    .withHooks[Props]
    .useContext(HelpContext.ctx)
    .render { (props, help) =>
      val page = (help.editUrl / help.user / help.project / "blob" / "main")
        .addPath(props.id.value)
      <.a(
        ^.cls :=? props.clazz.map(_.htmlClass),
        ^.href := page.toString,
        ^.onClick ==> { (e: ReactMouseEvent) =>
          e.stopPropagationCB *> e.preventDefaultCB *> help.displayedHelp.set(props.id.some)
        },
        Icons.Info
          .withClass(ExploreStyles.HelpIcon)
      )
    }
