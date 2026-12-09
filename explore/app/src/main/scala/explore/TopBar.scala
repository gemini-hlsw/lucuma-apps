// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore

import cats.effect.IO
import cats.syntax.all.*
import clue.FetchClient
import crystal.react.*
import crystal.react.hooks.*
import eu.timepit.refined.types.string.NonEmptyString
import explore.common.UserPreferencesQueries
import explore.components.ConnectionsStatus
import explore.components.ui.ExploreStyles
import explore.events.ExploreEvent
import explore.model.AppContext
import explore.model.AppRouter
import explore.model.Focused
import explore.model.GlobalPreferences
import explore.model.ProgramInfoList
import explore.model.ProgramSummaries
import explore.model.enums.AppTab
import explore.model.enums.Visible
import explore.model.reusability.given
import explore.programs.ProgramsPopup
import explore.users.RedeemInvitationsPopup
import explore.users.UserPreferencesPopup
import explore.utils.testId
import fs2.dom.BroadcastChannel
import japgolly.scalajs.react.*
import japgolly.scalajs.react.vdom.html_<^.*
import lucuma.core.enums.ExecutionEnvironment
import lucuma.core.model.GuestRole
import lucuma.core.model.Program
import lucuma.core.model.StandardRole
import lucuma.core.util.NewBoolean
import lucuma.react.common.*
import lucuma.react.primereact.Button
import lucuma.react.primereact.Image
import lucuma.react.primereact.MenuItem
import lucuma.react.primereact.PopupMenuRef
import lucuma.react.primereact.PopupTieredMenu
import lucuma.react.primereact.Toolbar
import lucuma.react.primereact.hooks.all.*
import lucuma.refined.*
import lucuma.ui.Resources
import lucuma.ui.components.About
import lucuma.ui.components.LoginStyles
import lucuma.ui.components.ThemeSubMenu
import lucuma.ui.enums.Theme
import lucuma.ui.layout.LayoutStyles
import lucuma.ui.primereact.*
import lucuma.ui.primereact.LucumaPrimeStyles
import lucuma.ui.reusability.given
import lucuma.ui.sso.SSOClient
import lucuma.ui.sso.UserVault
import lucuma.ui.syntax.all.given
import lucuma.ui.undo.UndoStacks
import org.scalajs.dom.window
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.extras.LogLevel
import org.typelevel.log4cats.extras.LogLevel.logLevelOrder
import queries.schemas.UserPreferencesDB

import java.net.URLEncoder
import java.nio.charset.StandardCharsets
import scala.scalajs.LinkingInfo

case class TopBar(
  vault:                      View[UserVault],
  programId:                  Option[Program.Id],
  programOrProposalReference: Option[String],
  undoStacks:                 View[UndoStacks[IO, ProgramSummaries]],
  programInfos:               ViewOpt[ProgramInfoList],
  theme:                      View[Theme],
  onLogout:                   IO[Unit],
  onRoleChange:               StandardRole => IO[Unit],
  globalPreferences:          View[GlobalPreferences]
) extends ReactFnProps(TopBar.component)

object TopBar:
  private type Props = TopBar

  private object IsAboutOpen             extends NewBoolean
  private object IsProgramOpen           extends NewBoolean
  private object IsUserPropertiesOpen    extends NewBoolean
  private object IsReedemInvitationsOpen extends NewBoolean

  // Create menu items with dependencies on inputs for a reusable list of items.
  private def menuItems(
    props:              Props,
    menuRef:            PopupMenuRef,
    openAbout:          Callback,
    openManagePrograms: Callback,
    openUserPrefs:      Callback,
    openRedeem:         Callback,
    sso:                SSOClient[IO],
    broadcastChannel:   BroadcastChannel[IO, ExploreEvent],
    environment:        ExecutionEnvironment,
    version:            NonEmptyString
  )(using
    router:             AppRouter
  )(using FetchClient[IO, UserPreferencesDB], Logger[IO]): List[MenuItem] =
    val user  = props.vault.get.user
    val role  = user.role
    val level = props.globalPreferences.get.logLevel

    def logout: IO[Unit] = sso.logout >> props.onLogout

    def setLogLevel(l: LogLevel): Callback =
      UserPreferencesQueries.LogLevelPreference
        .updateLogLevel[IO](user.id, l)
        .runAsync

    val recentPrograms =
      val stored = props.globalPreferences.get.lastOpenPrograms
      props.programId.fold(stored)(pid => pid :: stored.filterNot(_ === pid))

    val recentProgramsItem: List[MenuItem] =
      if recentPrograms.isEmpty then List.empty
      else
        val x =
          recentPrograms
            .map: programId =>
              val progRef = (AppTab.Observations, programId, Focused.None).some

              val programInfo =
                for {
                  pis <- props.programInfos.get
                  p   <- pis.get(programId)
                } yield p

              val name = programInfo.flatMap(_.name).map(_.value)

              // Show the program reference when available, falling back to the
              // proposal reference and finally the raw program id.
              val reference =
                programInfo
                  .flatMap: p =>
                    p.programReference.map(_.label).orElse(p.proposalReference.map(_.label))
                  .getOrElse(programId.show)

              val isCurrent = props.programId.exists(_ === programId)

              MenuItem.Custom(
                <.a(
                  LucumaPrimeStyles.MenuItemLink,
                  ^.href := router.pageUrl(progRef),
                  ^.onClick ==> (e =>
                    e.preventDefaultCB >> e.stopPropagationCB >>
                      (menuRef.hide(e) >> router.pushPage(progRef)).unless_(isCurrent)
                  )
                )(
                  <.div(ExploreStyles.RecentProgramId, ^.title := reference)(reference),
                  name.map(n => <.div(ExploreStyles.RecentProgramName, ^.title := n)(n))
                ),
                clazz = ExploreStyles.RecentProgramLink |+|
                  LucumaPrimeStyles.Disabled.when_(isCurrent)
              )
        List(
          MenuItem.SubMenu(
            label = "Recent Progs",
            icon = Icons.ListRadioSolid
          )(x*)
        )

    val firstItems =
      MenuItem.Item(
        label = "About Explore",
        icon = Icons.Info,
        command = openAbout
      ) +:
        (if props.programId.isDefined then
           List(
             MenuItem.Item(
               label = "Manage Programs",
               icon = Icons.ListCheck,
               command = openManagePrograms,
               id = "explore-menu-manage-programs"
             )
           ) ::: recentProgramsItem
         else recentProgramsItem)

    val lastCommonItems = List(
      MenuItem.Separator.some,
      MenuItem
        .Item(
          label = "Login with ORCID",
          icon = Image(
            src = Resources.OrcidLogo,
            clazz = ExploreStyles.OrcidIconMenu |+| LoginStyles.LoginOrcidIcon
          ),
          visible = role === GuestRole,
          command = sso.switchToORCID.runAsync
        )
        .some,
      MenuItem.Item(label = "Logout", icon = Icons.Logout, command = logout.runAsync).some
    ).flattenOption

    val lastItems =
      lastCommonItems :::
        (if LinkingInfo.developmentMode then
           List(
             // Used to test pwa toast via message, you can't see it on the same tab
             // Click on one but will be visible in other explore tabs
             MenuItem
               .Item(
                 label = "Test PWA Toast",
                 icon = Icons.CloudArrowUp,
                 command = broadcastChannel.postMessage(ExploreEvent.PWATestToast).runAsyncAndForget
               )
               .some,
             MenuItem
               .SubMenu(
                 label = "Log Level",
                 icon = Icons.BarCodeReadSolid,
                 visible = environment =!= ExecutionEnvironment.Production && role =!= GuestRole
               )(
                 MenuItem.Item(
                   label = "Info",
                   command = setLogLevel(LogLevel.Info),
                   disabled = level === LogLevel.Info,
                   icon = Icons.Info
                 ),
                 MenuItem.Item(
                   label = "Debug",
                   command = setLogLevel(LogLevel.Debug),
                   disabled = level === LogLevel.Debug,
                   icon = Icons.Bug
                 ),
                 MenuItem.Item(
                   label = "Trace",
                   command = setLogLevel(LogLevel.Trace),
                   disabled = level === LogLevel.Trace,
                   icon = Icons.PencilSolid
                 )
               )
               .some
           ).flattenOption
         else List.empty)

    val helpItems = List(
      MenuItem
        .Item(
          label = "User Manual",
          icon = Icons.BookOpen,
          command = Callback(
            window.open("https://www.gemini.edu/files/software/gpp/Explore_Manual.pdf", "_blank")
          )
        ),
      MenuItem
        .Item(
          label = "Help Desk",
          icon = Icons.ArrowUpRightFromSquareSolid,
          command = Callback(
            window
              .open("https://noirlab.atlassian.net/servicedesk/customer/portal/12", "_blank")
          )
        ),
      MenuItem
        .Item(
          label = "Feedback",
          icon = Icons.MessageLines,
          command = Callback(
            // entry.315019327 is a field we prepopulate with the sw version
            window.open(
              "https://docs.google.com/forms/d/e/1FAIpQLSfZMCjT2SvOG2bICKbUaZuCTp67glt_Z7n_J03nS-O-2b-_NQ/viewform?usp=pp_url&entry.315019327=" +
                URLEncoder.encode(version.value, StandardCharsets.UTF_8),
              "_blank"
            )
          )
        )
    )

    if role =!= GuestRole then
      firstItems :::
        List(
          MenuItem
            .Item(
              label = "User Preferences",
              icon = Icons.UserGears,
              command = openUserPrefs
            ),
          ThemeSubMenu(props.theme),
          MenuItem
            .Item(
              label = "Redeem invitations",
              icon = Icons.UserGroupSimple,
              command = openRedeem
            )
        ) ::: helpItems ::: lastItems
    else firstItems ::: List(ThemeSubMenu(props.theme)) ::: helpItems ::: lastItems

  private val component =
    ScalaFnComponent[Props]: props =>
      for
        ctx                     <- useGivenContext(AppContext)
        helpCtx                 <- useContext(HelpContext.ctx)
        isProgramsOpen          <- useState(IsProgramOpen(false))
        isAboutOpen             <- useStateView(IsAboutOpen(false))
        isUserPropertiesOpen    <- useState(IsUserPropertiesOpen(false))
        isReedemInvitationsOpen <- useState(IsReedemInvitationsOpen(false))
        menuRef                 <- usePopupMenuRef
        // Rebuild the menu when the role/prefs/program/theme or program infos change.
        menuItems               <- useMemo(
                                     (props.vault.get,
                                      props.globalPreferences.get,
                                      props.programId,
                                      props.theme.get,
                                      props.programInfos.get
                                     )
                                   ): (_, _, _, _, _) =>
                                     menuItems(
                                       props,
                                       menuRef,
                                       openAbout = isAboutOpen.set(IsAboutOpen(true)),
                                       openManagePrograms = isProgramsOpen.setState(IsProgramOpen(true)),
                                       openUserPrefs = isUserPropertiesOpen.setState(IsUserPropertiesOpen(true)),
                                       openRedeem =
                                         isReedemInvitationsOpen.setState(IsReedemInvitationsOpen(true)),
                                       ctx.sso,
                                       ctx.broadcastChannel,
                                       ctx.environment,
                                       ctx.version
                                     )
      yield
        val user = props.vault.get.user

        val programName =
          for {
            pis <- props.programInfos.get
            pid <- props.programId
            p   <- pis.get(pid)
            n   <- p.name
          } yield n.value

        React.Fragment(
          Toolbar(
            clazz = LayoutStyles.MainHeader,
            left = React.Fragment(
              <.span(ExploreStyles.MainTitlePrefix, LayoutStyles.MainTitle, s"Explore"),
              props.programOrProposalReference.map: r =>
                React.Fragment(<.span(ExploreStyles.MainTitlePrefix, LayoutStyles.MainTitle, "- "),
                               <.span(ExploreStyles.MainTitleProgramId, r)
                ),
              programName.map: n =>
                <.span(
                  ExploreStyles.MainTitleProgramName,
                  <.span(ExploreStyles.MainTitleSeparator, "/"),
                  <.span(ExploreStyles.MainTitleProgramId, n)
                )
            ),
            right = React.Fragment(
              if props.globalPreferences.get.exploreGuideButton === Visible.Shown then
                Button(
                  icon = Icons.RocketLaunch,
                  label = "Getting Started",
                  severity = Button.Severity.Secondary,
                  tooltip = "Guide",
                  clazz = ExploreStyles.GuideButton,
                  onClick = helpCtx.displayedHelp.set(Some("getting-started.md".refined))
                ).small.compact
              else EmptyVdom,
              <.span(LayoutStyles.MainUserName, testId := "explore-topbar-user")(user.displayName),
              RoleSwitch(props.vault, ctx.sso, props.onRoleChange),
              ConnectionsStatus(),
              Button(
                icon = Icons.Bars,
                text = true,
                severity = Button.Severity.Secondary,
                onClickE = menuRef.toggle
              ).withMods(testId := "explore-topbar-menu")
            )
          ),
          PopupTieredMenu(model = menuItems, clazz = ExploreStyles.TopMenu).withRef(menuRef.ref),
          if isAboutOpen.get.value then
            About(
              "Explore".refined,
              ExploreStyles.LoginTitle,
              ctx.version,
              isAboutOpen.as(IsAboutOpen.Value)
            )
          else EmptyVdom,
          if isProgramsOpen.value.value then
            ProgramsPopup(
              props.programId,
              user.id,
              props.vault.get.isStaff,
              props.programInfos,
              props.undoStacks,
              props.globalPreferences,
              isProgramsOpen.setState(IsProgramOpen(false)).some
            )
          else EmptyVdom,
          if isUserPropertiesOpen.value.value then
            UserPreferencesPopup(
              props.vault.get,
              isUserPropertiesOpen.setState(IsUserPropertiesOpen(false)).some,
              props.globalPreferences.zoom(GlobalPreferences.wavelengthUnits),
              props.globalPreferences.zoom(GlobalPreferences.exploreGuideButton)
            )
          else EmptyVdom,
          if isReedemInvitationsOpen.value.value then
            RedeemInvitationsPopup(
              props.vault.get,
              isReedemInvitationsOpen.setState(IsReedemInvitationsOpen(false)).some
            )
          else EmptyVdom
        )
