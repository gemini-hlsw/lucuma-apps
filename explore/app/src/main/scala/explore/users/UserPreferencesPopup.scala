// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.users

import cats.effect.IO
import cats.implicits.catsKernelOrderingForOrder
import cats.syntax.all.*
import clue.js.FetchJsClient
import crystal.react.*
import crystal.react.hooks.*
import explore.Icons
import explore.common.UserPreferencesQueries.GlobalUserPreferences
import explore.common.UserPreferencesQueries.GridLayouts
import explore.common.UserPreferencesQueries.WavelengthUnitsPreference
import explore.components.deleteConfirmation
import explore.components.ui.ExploreStyles
import explore.model.ApiKey
import explore.model.AppContext
import explore.model.IsActive
import explore.model.display.given
import explore.model.enums.Visible
import explore.model.enums.WavelengthUnits
import explore.model.reusability.given
import explore.syntax.ui.*
import japgolly.scalajs.react.*
import japgolly.scalajs.react.vdom.html_<^.*
import lucuma.core.enums.RoleType
import lucuma.core.model.StandardRole
import lucuma.core.model.StandardRole.Admin
import lucuma.core.model.StandardRole.Ngo
import lucuma.core.model.StandardRole.Pi
import lucuma.core.model.StandardRole.Staff
import lucuma.core.syntax.display.*
import lucuma.core.util.Enumerated
import lucuma.core.util.NewBoolean
import lucuma.core.util.NewType
import lucuma.react.common.ReactFnProps
import lucuma.react.primereact.*
import lucuma.react.syntax.*
import lucuma.react.table.*
import lucuma.refined.*
import lucuma.ui.LucumaStyles
import lucuma.ui.components.CopyControl
import lucuma.ui.components.SolarProgress
import lucuma.ui.primereact.*
import lucuma.ui.primereact.ToastCtx
import lucuma.ui.primereact.given
import lucuma.ui.sso.UserVault
import lucuma.ui.syntax.all.given
import lucuma.ui.syntax.effect.*
import lucuma.ui.syntax.pot.*
import lucuma.ui.table.*
import org.scalajs.dom.window
import org.typelevel.log4cats.Logger
import queries.common.SSOQueriesGQL.*
import queries.schemas.SSO

case class UserPreferencesPopup(
  vault:              UserVault,
  onClose:            Option[Callback] = none,
  units:              View[WavelengthUnits],
  exploreGuideButton: View[Visible]
) extends ReactFnProps(UserPreferencesPopup.component)

private object IsOpen extends NewBoolean
private type IsOpen = IsOpen.Type

object UserPreferencesPopup:
  private type Props = UserPreferencesPopup

  private val component = ScalaFnComponent
    .withHooks[Props]
    .useStateView(IsOpen(true))
    .render: (props, isOpen) =>
      val onHide =
        props.onClose.map(oc => isOpen.set(IsOpen(false)) >> oc).orEmpty

      Dialog(
        visible = isOpen.get.value,
        onHide = onHide,
        position = DialogPosition.Top,
        closeOnEscape = props.onClose.isDefined,
        closable = props.onClose.isDefined,
        dismissableMask = props.onClose.isDefined,
        resizable = false,
        clazz = LucumaPrimeStyles.Dialog.Small |+| ExploreStyles.ApiKeysPopup,
        header = "User Preferences"
      )(
        UserPreferencesContent(props.vault,
                               props.onClose,
                               isOpen.withOnMod(_ => onHide),
                               props.units,
                               props.exploreGuideButton
        )
      )

case class UserPreferencesContent(
  vault:              UserVault,
  onClose:            Option[Callback] = none,
  isOpen:             View[IsOpen],
  units:              View[WavelengthUnits],
  exploreGuideButton: View[Visible]
) extends ReactFnProps(UserPreferencesContent.component)

object UserPreferencesContent:
  private type Props = UserPreferencesContent

  private object IsCleaningTheCache extends NewBoolean
  private object IsDeletingLayouts  extends NewBoolean

  private object NewKey extends NewType[Option[String]]
  private type NewKey = NewKey.Type

  private val ColDef = ColumnDef[ApiKey]

  private val ActionsColumnId: ColumnId = ColumnId("actions")
  private val IdColumnId: ColumnId      = ColumnId("id")
  private val RoleColumnId: ColumnId    = ColumnId("role")

  private def roleType(role: StandardRole): RoleType = role match
    case _: Pi    => RoleType.Pi
    case _: Ngo   => RoleType.NGO
    case _: Staff => RoleType.Staff
    case _: Admin => RoleType.Admin

  private def createNewKey(
    keyRoleId: StandardRole.Id,
    active:    View[IsActive],
    newKey:    View[NewKey],
    vault:     UserVault
  )(using
    FetchJsClient[IO, SSO],
    Logger[IO]
  ) =
    (for {
      newKeyResult <- NewApiKey[IO]
                        .execute(keyRoleId, modParams = vault.addAuthorizationHeaderTo)
                        .raiseGraphQLErrors
      _            <- newKey.set(NewKey(newKeyResult.createApiKey.some)).toAsync
    } yield ()).switching(active.async, IsActive(_))

  private val component =
    ScalaFnComponent[Props]: props =>
      for
        ctx                <- useGivenContext(AppContext)
        active             <- useStateView[IsActive](IsActive(false))
        user               <-
          useEffectKeepResultWithDeps(active.get): _ =>
            UserQuery[IO].query(modParams = props.vault.addAuthorizationHeaderTo).raiseGraphQLErrors
        // id fo the new role id to create
        newKey             <- useStateView(NewKey(none))
        // Columns
        cols               <- useMemo(()): _ =>
                                List(
                                  ColDef(
                                    IdColumnId,
                                    _.id,
                                    "Id",
                                    _.value.toString
                                  ).sortable,
                                  ColDef(
                                    RoleColumnId,
                                    _.role.`type`,
                                    "Role",
                                    _.value.toString
                                  ).sortable,
                                  ColDef(
                                    ActionsColumnId,
                                    identity[ApiKey],
                                    "Delete",
                                    cell = { cell =>
                                      val keyId = cell.value.id

                                      val action = for {
                                        _ <-
                                          DeleteApiKey[IO].execute(keyId,
                                                                   modParams =
                                                                     props.vault.addAuthorizationHeaderTo
                                          )
                                        _ <- newKey.set(NewKey(none)).toAsync
                                      } yield ()

                                      val deleteKey = deleteConfirmation(
                                        s"This action will delete the key with id: $keyId. This action cannot be reversed.",
                                        "Key delete",
                                        "Yes, delete",
                                        action,
                                        active
                                      )

                                      <.div(
                                        ExploreStyles.ApiKeyDelete,
                                        Button(
                                          icon = Icons.Trash,
                                          severity = Button.Severity.Secondary,
                                          onClick = deleteKey,
                                          tooltip = s"Delete key $keyId"
                                        ).mini.compact
                                      )
                                    },
                                    size = 35.toPx
                                  )
                                )
        // Rows
        rows               <- useMemo(user.value.toOption.foldMap(_.user.apiKeys)): apiKeys =>
                                apiKeys.sortBy(_.id)
        table              <- useReactTable:
                                TableOptions(cols, rows, enableSorting = true, enableColumnResizing = false)
        newRoleType        <- useStateView(RoleType.Pi)
        isCleaningTheCache <- useState(IsCleaningTheCache(false))
        isDeletingLayouts  <- useStateView(IsDeletingLayouts(false))
      yield
        val layoutsPopup = ToastCtx[IO].showToast(
          MessageItem(
            content = <.div(
              ExploreStyles.ExplorePromptToast,
              <.span(
                "Layouts reset. You may need to reload page for it to take effect."
              ),
              Button(size = Button.Size.Small, onClick = Callback(window.location.reload()))(
                "Reload ..."
              )
            ),
            clazz = LucumaStyles.Toast,
            sticky = false
          )
        )

        val unitsView = props.units.withOnMod { units =>
          WavelengthUnitsPreference
            .updateWavelengthUnits(props.vault.user.id, units)
            .runAsyncAndForget
        }

        val guideButtonView = props.exploreGuideButton.withOnMod { visible =>
          GlobalUserPreferences
            .storeExploreGuideButtonPreference(props.vault.user.id, visible)
            .runAsyncAndForget
        }

        val (currentRole, otherRoles) = props.vault.extractRoles
        val allRoles                  = currentRole.toList ++ otherRoles

        val id   = props.vault.user.id
        val name = props.vault.user.displayName
        val role = currentRole.map(r => roleType(r).shortName).orEmpty

        user.value.renderPot(
          _ => {
            val requestCacheClean =
              for {
                _ <- isCleaningTheCache.setState(IsCleaningTheCache(true)).toAsync
                _ <- ctx.workerClients.clearAll(
                       isCleaningTheCache.setState(IsCleaningTheCache(false)).toAsync
                     )
              } yield ()

            val cleanCacheButton =
              Button(
                label = "Clean local cache",
                disabled = isCleaningTheCache.value.value,
                loading = isCleaningTheCache.value.value,
                icon = Icons.Trash,
                onClick = requestCacheClean.runAsyncAndForget
              ).small.compact

            val closeButton =
              Button(
                label = "Close",
                severity = Button.Severity.Success,
                disabled = isCleaningTheCache.value.value,
                loading = isCleaningTheCache.value.value,
                onClick = props.isOpen.set(IsOpen(false))
              ).small.compact

            val deleteGridLayoutsButton =
              Button(
                label = "Reset Tile Layouts",
                disabled = isDeletingLayouts.get.value,
                loading = isDeletingLayouts.get.value,
                icon = Icons.Trash,
                tooltip = "Revert to the default tile layouts for the various tabs",
                onClick = (GridLayouts
                  .deleteLayoutsPreference(props.vault.user.id)
                  .switching(isDeletingLayouts.async,
                             IsDeletingLayouts(_)
                  ) *> layoutsPopup).runAsyncAndForget
              ).small.compact

            val unsupportedRoles = Enumerated[RoleType].all.filterNot { rt =>
              allRoles.exists(r => roleType(r) === rt)
            }
            val currentKeyRoleId = allRoles.find(r => roleType(r) === newRoleType.get).map(_.id)

            React.Fragment(
              Divider(),
              <.div(LucumaPrimeStyles.FormColumnCompact)(
                <.label(LucumaPrimeStyles.FormFieldLabel, "ID: "),
                <.label(LucumaPrimeStyles.FormField, id.show),
                <.label(LucumaPrimeStyles.FormFieldLabel, "Name: "),
                <.label(LucumaPrimeStyles.FormField, name),
                <.label(LucumaPrimeStyles.FormFieldLabel, "Role: "),
                <.label(LucumaPrimeStyles.FormField, role)
              ),
              Divider(),
              <.div(LucumaPrimeStyles.FormColumnCompact |+| ExploreStyles.WavelengthUnits)(
                <.label(LucumaPrimeStyles.FormFieldLabel, "Wavelength Units:"),
                SelectButtonEnumView(
                  id = "wavelength-units".refined,
                  view = unitsView,
                  disabled = active.get.value,
                  buttonClass = LucumaPrimeStyles.Tiny |+| LucumaPrimeStyles.Compact
                )
              ),
              Divider(),
              <.div(LucumaPrimeStyles.FormColumnCompact)(
                CheckboxView(
                  id = "explore-guide-button".refined,
                  value = guideButtonView.as(Visible.Value),
                  label = "Show/Hide Getting Started"
                )
              ),
              Divider(),
              <.h4("API Keys:"),
              <.div(ExploreStyles.ApiKeysTable)(
                PrimeAutoHeightVirtualizedTable(
                  table,
                  estimateSize = _ => 32.toPx,
                  striped = true,
                  compact = Compact.Very,
                  tableMod =
                    ExploreStyles.ApiKeysTableMod |+| ExploreStyles.ExploreTable |+| ExploreStyles.ExploreBorderTable,
                  emptyMessage = "No keys available"
                )
              ),
              Divider(),
              newKey.get.value.map { k =>
                <.div(LucumaPrimeStyles.FormColumnCompact)(
                  <.label(LucumaPrimeStyles.FormFieldLabel, "Key: "),
                  <.div(ExploreStyles.NewApiKeyValue)(
                    <.label(ExploreStyles.NewApiKey, k),
                    CopyControl("", k)
                  ),
                  <.label(ExploreStyles.NewApiKeyLabel, "This API key won't be displayed again.")
                )
              },
              <.div(
                ExploreStyles.UserPreferencesNewKey,
                Button(
                  label = "New Key with role: ",
                  icon = Icons.New,
                  severity = Button.Severity.Success,
                  disabled = active.get.value,
                  loading = active.get.value,
                  onClick = currentKeyRoleId
                    .map(createNewKey(_, active, newKey, props.vault))
                    .map(_.runAsync)
                    .getOrEmpty
                ).small.compact,
                EnumDropdownView(
                  id = "new-key-role".refined,
                  exclude = unsupportedRoles.toSet,
                  value = newRoleType,
                  disabled = active.get.value
                )
              ),
              Divider(),
              <.div(
                ExploreStyles.UserPreferencesFooter,
                cleanCacheButton,
                deleteGridLayoutsButton,
                closeButton
              )
            )
          },
          pendingRender = <.div(ExploreStyles.EmptyUserPreferences, SolarProgress())
        )
