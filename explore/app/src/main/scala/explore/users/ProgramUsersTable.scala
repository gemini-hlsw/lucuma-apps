// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.users

import cats.Order.given
import cats.data.NonEmptySet
import cats.effect.IO
import cats.syntax.all.*
import crystal.react.*
import crystal.react.hooks.*
import eu.timepit.refined.cats.given
import eu.timepit.refined.types.string.NonEmptyString
import explore.Icons
import explore.components.deleteConfirmation
import explore.components.ui.ExploreStyles
import explore.components.ui.PartnerFlags
import explore.model.AppContext
import explore.model.IsActive
import explore.model.ProgramUser
import explore.model.ProgramUser.Status.*
import explore.model.User
import explore.model.UserInvitation
import explore.model.UserInvitation.DeliveryStatus.*
import explore.model.display.given
import explore.model.inputCodecs
import explore.model.reusability.given
import explore.services.OdbApi
import japgolly.scalajs.react.*
import japgolly.scalajs.react.vdom.html_<^.*
import lucuma.core.enums.EducationalStatus
import lucuma.core.enums.ExchangePartner
import lucuma.core.enums.Gender
import lucuma.core.enums.Partner
import lucuma.core.enums.ProgramUserRole
import lucuma.core.model.PartnerLink
import lucuma.core.syntax.all.*
import lucuma.core.util.Enumerated
import lucuma.react.common.Css
import lucuma.react.common.ReactFnProps
import lucuma.react.floatingui.syntax.*
import lucuma.react.primereact.Button
import lucuma.react.primereact.Checkbox
import lucuma.react.primereact.Message
import lucuma.react.primereact.OverlayPanelRef
import lucuma.react.primereact.SelectItem
import lucuma.react.primereact.TooltipOptions
import lucuma.react.primereact.hooks.all.*
import lucuma.react.syntax.*
import lucuma.react.table.*
import lucuma.ui.primereact.*
import lucuma.ui.primereact.given
import lucuma.ui.react.given
import lucuma.ui.sso.UserVault
import lucuma.ui.syntax.all.given
import lucuma.ui.table.*
import lucuma.ui.utils.*
import monocle.Iso
import org.typelevel.log4cats.Logger

import scala.collection.immutable.SortedSet
import scala.scalajs.js.JSConverters.*

/**
 * `partnerLeads` names the investigators who are partner leads, for a proposal whose time is split
 * among partners. It is empty when the proposal has no partner splits, and the Lead column is then
 * hidden.
 */
case class ProgramUsersTable(
  users:        View[List[ProgramUser]],
  mode:         ProgramUsersTable.Mode,
  partnerLeads: Option[Set[ProgramUser.Id]] = none
) extends ReactFnProps(ProgramUsersTable.component):
  import ProgramUsersTable.Column
  import ProgramUsersTable.Mode

  private val filterRoles: NonEmptySet[ProgramUserRole] = mode match
    case Mode.CoIs(_, _, _, _) =>
      NonEmptySet.of(ProgramUserRole.Pi, ProgramUserRole.Coi, ProgramUserRole.CoiRO)
    case Mode.SupportPrimary   => NonEmptySet.of(ProgramUserRole.SupportPrimary)
    case Mode.SupportSecondary => NonEmptySet.of(ProgramUserRole.SupportSecondary)
    case Mode.DataSharing(_)   =>
      NonEmptySet.fromSetUnsafe(
        SortedSet.from(
          Enumerated[ProgramUserRole].all
        ) - ProgramUserRole.Pi - ProgramUserRole.SupportPrimary - ProgramUserRole.SupportSecondary
      )

  private val hiddenColumns: Set[ProgramUsersTable.Column] = mode match
    case Mode.CoIs(_, proposalIsRo, userIsRoCoi, isClassical) =>
      Set(Column.DataAccess) ++
        (if (partnerLeads.isDefined) Set.empty else Set(Column.Lead)) ++
        (if (isClassical) Set.empty else Set(Column.Visitor)) ++
        (if (proposalIsRo || userIsRoCoi) Set(Column.Actions) else Set.empty)
    case Mode.SupportPrimary | Mode.SupportSecondary          =>
      Set(
        Column.Partner,
        Column.Lead,
        Column.EducationalStatus,
        Column.Thesis,
        Column.Gender,
        Column.Affiliation,
        Column.Role,
        Column.OrcidId,
        Column.Status,
        Column.DataAccess,
        Column.Visitor,
        Column.Actions
      )
    case Mode.DataSharing(_)                                  =>
      Set(
        Column.Partner,
        Column.Lead,
        Column.EducationalStatus,
        Column.Thesis,
        Column.Gender,
        Column.Affiliation,
        Column.Visitor
      )

object ProgramUsersTable:
  enum Mode:
    case CoIs(
      vault:              UserVault,
      proposalIsReadonly: Boolean,
      userIsReadonlyCoi:  Boolean,
      userIsVisitor:      Boolean
    )
    case SupportPrimary
    case SupportSecondary
    case DataSharing(vault: UserVault)

  private case class TableMeta(
    users:              View[List[ProgramUser]],
    mode:               Mode,
    isActive:           View[IsActive],
    overlayPanelRef:    OverlayPanelRef,
    createInviteStatus: View[CreateInviteStatus],
    currentProgUserId:  View[Option[ProgramUser.Id]],
    partnerLeads:       Set[ProgramUser.Id]
  ):
    val userId: Option[User.Id] = mode match
      case Mode.CoIs(vault, _, _, _)                   => vault.user.id.some
      case Mode.SupportPrimary | Mode.SupportSecondary => none
      case Mode.DataSharing(vault)                     => vault.user.id.some

    val userIsPi: Boolean = userId.fold(false)(id =>
      users.get.exists(pu => pu.user.exists(_.id === id) && pu.role === ProgramUserRole.Pi)
    )

    // if they can invite, revoke and delete this program user. As in the ODB, a
    // CoI may manage read-only CoIs, but only the PI (or staff) may manage CoIs.
    def canManageUser(pu: ProgramUser): Boolean = mode match
      case Mode.CoIs(vault, proposalIsRo, userIsRoCoi, _) =>
        !proposalIsRo && !userIsRoCoi && pu.role =!= ProgramUserRole.Pi &&
        (pu.role =!= ProgramUserRole.Coi || vault.isStaffOrAdmin || userIsPi)
      case Mode.SupportPrimary | Mode.SupportSecondary    => false
      case Mode.DataSharing(_)                            => userIsPi && pu.role === ProgramUserRole.External

    def isCurrentUser(pu: ProgramUser): Boolean =
      (userId, pu.user).mapN((uid, p) => uid === p.id).getOrElse(false)

    // for the user specific fields - readonly COIs can edit their own.
    def canEditUserFields(pu: ProgramUser): Boolean = mode match
      case Mode.CoIs(_, proposalIsRo, userIsRoCoi, _)  =>
        !proposalIsRo && (!userIsRoCoi || isCurrentUser(pu))
      case Mode.SupportPrimary | Mode.SupportSecondary => false
      case Mode.DataSharing(_)                         => userIsPi && pu.role === ProgramUserRole.External

    val userCanChangeCoiAccess: Boolean = mode match
      case Mode.CoIs(vault, proposalIsRo, userIsRoCoi, _) =>
        !proposalIsRo && (vault.isStaffOrAdmin || userIsPi)
      case Mode.SupportPrimary | Mode.SupportSecondary    => false
      case Mode.DataSharing(_)                            => false

    // The ODB only lets the current PI or a staff (or greater) user transfer the PI
    // role, and only to a full-access CoI. We additionally require the CoI to have
    // accepted their invitation, so that the new PI has an actual user account.
    def canPromoteToPi(pu: ProgramUser): Boolean = mode match
      case Mode.CoIs(vault, proposalIsRo, _, _)        =>
        !proposalIsRo && (vault.isStaffOrAdmin || userIsPi) &&
        pu.role === ProgramUserRole.Coi && pu.isConfirmed
      case Mode.SupportPrimary | Mode.SupportSecondary => false
      case Mode.DataSharing(_)                         => false

    val canChangeDataAccess: Boolean = mode match
      case Mode.CoIs(_, _, _, _)                       => false
      case Mode.SupportPrimary | Mode.SupportSecondary => false
      case Mode.DataSharing(_)                         => userIsPi

  private val partnerLinkIso: Iso[PartnerLink, Option[PartnerLink]] =
    Iso[PartnerLink, Option[PartnerLink]] {
      case PartnerLink.HasUnspecifiedPartner => none[PartnerLink]
      case p                                 => Some(p)
    } {
      case Some(pl) => pl
      case None     => PartnerLink.HasUnspecifiedPartner
    }

  private val ColDef = ColumnDef[View[ProgramUser]].WithTableMeta[TableMeta]

  private enum Column(
    protected[ProgramUsersTable] val tag:    String,
    protected[ProgramUsersTable] val header: String
  ):
    val id: ColumnId = ColumnId(tag)

    case Name              extends Column("name", "Name")
    case Partner           extends Column("partner", "Partner")
    case Lead              extends Column("lead", "Lead")
    case Email             extends Column("email", "Email")
    case EducationalStatus extends Column("education", "Education")
    case Thesis            extends Column("thesis", "Thesis")
    case Gender            extends Column("gender", "Gender")
    case Affiliation       extends Column("affiliation", "Affiliation")
    case OrcidId           extends Column("orcid-id", "ORCID")
    case Role              extends Column("role", "Role")
    case DataAccess        extends Column("data-access", "Data Access")
    case Visitor           extends Column("visitor", "Visitor")
    case Status            extends Column("status", "Status")
    case Actions           extends Column("actions", "")

  private def column[V](
    column:   Column,
    accessor: View[ProgramUser] => V
  ): ColumnDef.Single.WithTableMeta[View[ProgramUser], V, TableMeta] =
    ColDef(column.id, accessor, column.header)

  val partnerLinkOptions: List[PartnerLink] =
    PartnerLink.HasNonPartner :: (Enumerated[Partner].all.map { p =>
      PartnerLink.HasGeminiPartner(p)
    } ++ Enumerated[ExchangePartner].all.map { ep =>
      PartnerLink.HasExchangePartner(ep)
    })

  private def partnerItem(pl: PartnerLink): VdomNode = pl match {
    case PartnerLink.HasGeminiPartner(p)    =>
      <.div(
        ExploreStyles.PartnerFlagItem,
        <.img(
          ^.src := PartnerFlags.smallFlag(p),
          ^.alt := s"${p.shortName} Flag",
          ExploreStyles.PartnerSplitFlag
        ),
        p match {
          case Partner.UH => "U of Hawaii"
          case p          => p.shortName
        }
      )
    case PartnerLink.HasExchangePartner(ep) => ep.tag.capitalize
    case PartnerLink.HasNonPartner          => <.div("No Partner")
    case _                                  => "Unspecified Partner"
  }

  /**
   * Flags a missing value that would keep the proposal from being submitted. Only investigators
   * must be complete, so support and external users are left alone, and a field the user cannot
   * currently edit is not nagged about.
   */
  private def warnIfEmpty(pu: ProgramUser, isEmpty: Boolean, disabled: Boolean): Css =
    ExploreStyles.WarningInput.when_(isEmpty && pu.role.isInvestigator && !disabled)

  private def partnerSelector(
    pu:       ProgramUser,
    value:    View[Option[PartnerLink]],
    disabled: Boolean
  ): VdomNode =
    FormDropdownOptional(
      id = NonEmptyString.unsafeFrom(s"${pu.id}-partner"),
      value = value.get,
      onChange = value.set,
      options = partnerLinkOptions.map { pl =>
        new SelectItem[PartnerLink](value = pl, label = pl.toString)
      },
      clazz = ExploreStyles.PartnerSelector |+| warnIfEmpty(pu, value.get.isEmpty, disabled),
      showClear = true,
      disabled = disabled,
      itemTemplate = pl => partnerItem(pl.value),
      valueTemplate = pl => partnerItem(pl.value),
      emptyMessageTemplate = "Select a partner"
    )

  private def deleteUserButton(
    programUserId: ProgramUser.Id,
    users:         View[List[ProgramUser]],
    isActive:      View[IsActive]
  )(using odbApi: OdbApi[IO])(using Logger[IO]): VdomNode =
    val action: IO[Unit] =
      odbApi.deleteProgramUser(programUserId) *>
        users.mod(_.filterNot(_.id === programUserId)).to[IO]

    val delete = deleteConfirmation(
      s"This action will remove the user from this proposal. This action cannot be reversed.",
      "Remove user",
      "Yes",
      action.void,
      isActive
    )
    Button(
      icon = Icons.Trash,
      severity = Button.Severity.Secondary,
      disabled = isActive.get.value,
      onClick = delete,
      tooltip = "Remove user from proposal",
      tooltipOptions = TooltipOptions.Left
    ).mini.compact

  // `ProgramDetails.allUsers` treats the head of the list as the PI, so the promoted
  // user has to move to the front as well as have its role changed.
  private def promotePi(newPiId: ProgramUser.Id)(users: List[ProgramUser]): List[ProgramUser] =
    val updated        = users.map: pu =>
      if (pu.id === newPiId) ProgramUser.role.replace(ProgramUserRole.Pi)(pu)
      else if (pu.role === ProgramUserRole.Pi) ProgramUser.role.replace(ProgramUserRole.Coi)(pu)
      else pu
    val (newPi, other) = updated.partition(_.role === ProgramUserRole.Pi)
    newPi ++ other

  private def promoteToPiButton(
    newPi:    ProgramUser,
    users:    View[List[ProgramUser]],
    isActive: View[IsActive]
  )(using odbApi: OdbApi[IO], toastCtx: ToastCtx[IO])(using Logger[IO]): VdomNode =
    // The PI change was applied even when there are warnings, e.g. a notification email that
    // could not be sent. Keep them on screen so the user can contact the person some other way.
    val action: IO[Unit] =
      odbApi
        .changePrincipalInvestigator(newPi.id)
        .flatMap: result =>
          users.mod(promotePi(newPi.id)).to[IO] *>
            result.warnings.traverse_(
              _.traverse_(w => toastCtx.showToast(w, Message.Severity.Warning, sticky = true))
            )

    val promote: Callback =
      deleteConfirmation(
        "Promote CoI to PI? This can only be undone by the new PI or staff.",
        "Promote to PI",
        "Yes, promote",
        action,
        isActive,
        icon = Icons.MissingInfoIcon
      )

    Button(
      icon = Icons.RocketLaunchLight,
      severity = Button.Severity.Secondary,
      disabled = isActive.get.value,
      onClick = promote,
      tooltip = "Promote to PI",
      tooltipOptions = TooltipOptions.Left
    ).mini.compact

  private def inviteUserButton(
    programUser: View[ProgramUser],
    tableMeta:   TableMeta
  ): VdomNode =
    Button(
      severity = Button.Severity.Secondary,
      disabled = tableMeta.isActive.get.value ||
        tableMeta.createInviteStatus.get == CreateInviteStatus.Running,
      icon = Icons.PaperPlaneTop,
      tooltip = s"Send invitation",
      tooltipOptions = TooltipOptions.Left,
      onClickE = e =>
        tableMeta.currentProgUserId.set(programUser.get.id.some) >>
          tableMeta.overlayPanelRef.toggle(e)
    ).mini.compact

  private def revokeInvitationButton(
    programUser: View[ProgramUser],
    invitation:  UserInvitation,
    isActive:    View[IsActive]
  )(using odbApi: OdbApi[IO])(using Logger[IO]): VdomNode =
    val action: IO[Unit] =
      odbApi.revokeUserInvitation(invitation.id) *>
        programUser.zoom(ProgramUser.invitations).mod(_.filterNot(_.id === invitation.id)).to[IO]

    val revoke: Callback =
      deleteConfirmation(
        s"This action will revoke the invitation to ${invitation.email}. This action cannot be reversed.",
        "Revoke invitation",
        "Yes, revoke",
        action.void,
        isActive
      )

    Button(
      icon = Icons.Ban,
      severity = Button.Severity.Secondary,
      disabled = isActive.get.value,
      onClick = revoke,
      tooltip = s"Revoke invitation",
      tooltipOptions = TooltipOptions.Left
    ).mini.compact

  private def statusIcon(status: ProgramUser.Status): TagMod =
    status match
      case Confirmed               => TagMod.empty
      case NotInvited              => TagMod.empty
      case Invited(deliveryStatus) =>
        deliveryStatus match
          case Success(message)    => <.span(Icons.SuccessCheckmark).withTooltip(message)
          case InProgress(message) => <.span(Icons.Info).withTooltip(message)
          case Failed(message)     => <.span(Icons.ErrorIcon).withTooltip(message)

  private val CoIRoles: Set[ProgramUserRole]    = Set(ProgramUserRole.Coi, ProgramUserRole.CoiRO)
  private val NonCoIRoles: Set[ProgramUserRole] = Enumerated[ProgramUserRole].all.toSet -- CoIRoles

  private def columns(using
    odbApi: OdbApi[IO]
  )(using
    Logger[IO],
    ToastCtx[IO]
  ): List[ColumnDef.WithTableMeta[View[ProgramUser], ?, TableMeta]] =
    List(
      ColDef(
        Column.Name.id,
        identity,
        Column.Name.header,
        cell = c =>
          c.table.options.meta.map: meta =>
            val pu: ProgramUser               = c.value.get
            val programUserId: ProgramUser.Id = pu.id
            val canEdit                       = meta.canEditUserFields(pu)

            // In explore, we'll always set the credit name, but a user could have
            // updated the preferred profile via the API and set given and family names.
            // These would be the fallback before the user.profile.
            if canEdit
            then
              val view: View[Option[NonEmptyString]] =
                c.value
                  .zoom(ProgramUser.preferredCreditName)
                  .withOnMod: ones =>
                    odbApi.updateUserPreferredName(programUserId, ones.map(_.value)).runAsync

              FormInputTextView(
                id = NonEmptyString.unsafeFrom(s"${programUserId}-name"),
                value = view,
                disabled = meta.isActive.get.value,
                codec = inputCodecs.NonEmptyTextOptional,
                placeholder = pu.name,
                groupClass = warnIfEmpty(pu, pu.name.trim.isEmpty, meta.isActive.get.value)
              ).clearable: VdomNode
            else pu.name: VdomNode
      ).sortableBy(_.get.name),
      ColDef(
        Column.Email.id,
        identity,
        Column.Email.header,
        cell = c =>
          c.table.options.meta.map: meta =>
            val pu: ProgramUser               = c.value.get
            val programUserId: ProgramUser.Id = pu.id
            val canEdit                       = meta.canEditUserFields(pu)
            if canEdit then
              val view = c.value
                .zoom(ProgramUser.preferredEmail)
                .withOnMod: oe =>
                  odbApi.updateUserPreferredEmail(programUserId, oe.map(_.value.value)).runAsync

              FormInputTextView(
                id = NonEmptyString.unsafeFrom(s"${programUserId}-email"),
                value = view,
                disabled = meta.isActive.get.value,
                codec = inputCodecs.EmailOptional,
                validateOnPaste = false,
                placeholder = pu.email.orUndefined,
                groupClass = warnIfEmpty(pu, pu.email.isEmpty, meta.isActive.get.value)
              ).clearable: VdomNode
            else pu.email.getOrElse("-"): VdomNode
      ).sortableBy(_.get.email),
      ColDef(
        Column.Partner.id,
        _.zoom(ProgramUser.partnerLink),
        Column.Partner.header,
        enableSorting = true,
        enableResizing = true,
        cell = c =>
          c.table.options.meta.map: meta =>
            val cell: View[ProgramUser]              = c.row.original
            val programUserId: ProgramUser.Id        = cell.get.id
            val plView: View[PartnerLink]            = c.value.withOnMod: pl =>
              odbApi.updateUserPartner(programUserId, pl).runAsync
            val plOptView: View[Option[PartnerLink]] = plView.zoom(partnerLinkIso)
            val canEdit                              = meta.canEditUserFields(cell.get)

            partnerSelector(cell.get, plOptView, !canEdit || meta.isActive.get.value)
      ).sortableBy(_.get.toString),
      // Partner leads are chosen in the partner splits editor; here they are only shown.
      ColDef(
        Column.Lead.id,
        _.get.id,
        Column.Lead.header,
        cell = c =>
          c.table.options.meta.map: meta =>
            if meta.partnerLeads.contains(c.value) then
              <.span(Icons.Star).withTooltip("Partner lead"): VdomNode
            else EmptyVdom,
        enableSorting = false,
        size = 55.toPx
      ),
      ColDef(
        Column.EducationalStatus.id,
        _.zoom(ProgramUser.educationalStatus),
        Column.EducationalStatus.header,
        enableSorting = true,
        enableResizing = true,
        cell = c =>
          val cell                          = c.row.original
          val programUserId: ProgramUser.Id = cell.get.id
          c.table.options.meta.map: meta =>
            val view: View[Option[EducationalStatus]] =
              c.value.withOnMod: es =>
                odbApi.updateUserES(programUserId, es).runAsync
            val canEdit                               = meta.canEditUserFields(cell.get)

            EnumDropdownOptionalView(
              id = NonEmptyString.unsafeFrom(s"$programUserId-es"),
              value = view,
              showClear = true,
              itemTemplate = _.value.shortName,
              valueTemplate = _.value.shortName,
              emptyMessageTemplate = "No Selection",
              disabled = !canEdit || meta.isActive.get.value,
              clazz = ExploreStyles.PartnerSelector |+|
                warnIfEmpty(cell.get, view.get.isEmpty, !canEdit || meta.isActive.get.value)
            )
      ).sortableBy(_.get.toString),
      ColDef(
        Column.Thesis.id,
        _.zoom(ProgramUser.thesis),
        Column.Thesis.header,
        cell = c =>
          val cell                          = c.row.original
          val programUserId: ProgramUser.Id = cell.get.id

          c.table.options.meta.map: meta =>
            val view    = c.value
              .withOnMod(th => odbApi.updateUserThesis(programUserId, th).runAsync)
            val canEdit = meta.canEditUserFields(cell.get)

            Checkbox(
              id = s"$programUserId-thesis",
              checked = view.get.getOrElse(false),
              disabled = !canEdit || meta.isActive.get.value,
              onChange = r => view.set(r.some)
            )
        ,
        size = 80.toPx
      ).sortableBy(_.get),
      ColDef(
        Column.Gender.id,
        _.zoom(ProgramUser.gender),
        Column.Gender.header,
        cell = c =>
          val cell                          = c.row.original
          val programUserId: ProgramUser.Id = cell.get.id

          c.table.options.meta.map: meta =>
            val view    = c.value
              .withOnMod(th => odbApi.updateUserGender(programUserId, th).runAsync)
            val canEdit = meta.canEditUserFields(cell.get)

            EnumOptionalDropdown[Gender](
              id = NonEmptyString.unsafeFrom(s"$programUserId-gender"),
              value = view.get,
              showClear = true,
              itemTemplate = _.value.shortName,
              valueTemplate = _.value.shortName,
              emptyMessageTemplate = "No Selection",
              disabled = !canEdit || meta.isActive.get.value,
              clazz = ExploreStyles.PartnerSelector,
              onChange = view.set
            )
      ).sortableBy(_.get.toString),
      ColDef(
        Column.Affiliation.id,
        _.zoom(ProgramUser.affiliation),
        Column.Affiliation.header,
        cell = c =>
          val cell                          = c.row.original
          val programUserId: ProgramUser.Id = cell.get.id

          c.table.options.meta.map: meta =>
            val view    = c.value
              .withOnMod(aff => odbApi.updateUserAffiliation(programUserId, aff).runAsync)
            val canEdit = meta.canEditUserFields(cell.get)

            FormInputTextView(
              id = NonEmptyString.unsafeFrom(s"$programUserId-affiliation"),
              value = view,
              disabled = !canEdit || meta.isActive.get.value,
              codec = inputCodecs.NonEmptyTextOptional,
              groupClass =
                warnIfEmpty(cell.get, view.get.isEmpty, !canEdit || meta.isActive.get.value)
            ): VdomNode
      ).sortableBy(_.get.toString),
      column(Column.OrcidId, _.get.user.flatMap(_.orcidId).foldMap(_.value)).sortable,
      ColDef(
        Column.Role.id,
        _.zoom(ProgramUser.role),
        Column.Role.header,
        cell = c =>
          val currentRole = c.value.get
          c.table.options.meta.map: meta =>
            if meta.userCanChangeCoiAccess && CoIRoles.contains(currentRole) then
              val programUserId = c.row.original.get.id
              val view          =
                c.value.withOnMod: role =>
                  odbApi.changeProgramUserRole(programUserId, role).runAsync

              EnumDropdownView(
                id = NonEmptyString.unsafeFrom(s"$programUserId-role"),
                value = view,
                exclude = NonCoIRoles,
                clazz = ExploreStyles.PartnerSelector
              ): VdomNode
            else currentRole.shortName: VdomNode
      ).sortableBy(_.get),
      ColDef(
        Column.DataAccess.id,
        _.zoom(ProgramUser.hasDataAccess),
        Column.DataAccess.header,
        cell = c =>
          val cell                          = c.row.original
          val programUserId: ProgramUser.Id = cell.get.id

          c.table.options.meta.map: meta =>
            val view = c.value
              .withOnMod(hda => odbApi.updateUserHasDataAccess(programUserId, hda).runAsync)

            Checkbox(
              id = s"$programUserId-has-data-access",
              checked = view.get,
              disabled = !meta.canChangeDataAccess || meta.isActive.get.value,
              onChange = r => view.set(r)
            )
      ).sortableBy(_.get),
      ColDef(
        Column.Visitor.id,
        _.zoom(ProgramUser.classicalVisitor),
        Column.Visitor.header,
        cell = c =>
          val cell                          = c.row.original
          val programUserId: ProgramUser.Id = cell.get.id

          c.table.options.meta.map: meta =>
            val view    = c.value
              .withOnMod(co => odbApi.updateUserClassicalVisitor(programUserId, co).runAsync)
            val canEdit = meta.canEditUserFields(cell.get)

            Checkbox(
              id = s"$programUserId-classical-observer",
              checked = view.get,
              disabled = !canEdit || meta.isActive.get.value,
              onChange = r => view.set(r)
            )
      ).sortableBy(_.get),
      ColDef(
        Column.Status.id,
        _.get.status,
        Column.Status.header,
        cell = c =>
          val status = c.value
          val icon   = statusIcon(status)
          <.span(icon, " ", status.message)
      ).sortableBy(_.message),
      ColDef(
        Column.Actions.id,
        identity,
        "",
        enableResizing = false,
        cell = cell =>
          cell.table.options.meta.map: meta =>
            val programUserView = cell.value
            val programUser     = programUserView.get
            val programUserId   = programUser.id
            val status          = programUser.status

            val manageButtons: TagMod =
              if (meta.canManageUser(programUser))
                TagMod(
                  deleteUserButton(
                    programUserId,
                    meta.users,
                    meta.isActive
                  ),
                  inviteUserButton(programUserView, meta)
                    .when(status === ProgramUser.Status.NotInvited),
                  programUser.activeInvitation
                    .map(invitation =>
                      revokeInvitationButton(
                        programUserView,
                        invitation,
                        meta.isActive
                      )
                        .when(status.isInvited)
                    )
                    .orEmpty
                )
              else TagMod.empty

            <.span(
              manageButtons,
              promoteToPiButton(programUser, meta.users, meta.isActive)
                .when(meta.canPromoteToPi(programUser))
            )
        ,
        size = 110.toPx
      )
    )

  private val component =
    ScalaFnComponent[ProgramUsersTable](props =>
      for {
        _                  <- useGivenContext(AppContext)
        isActive           <- useStateView(IsActive(false))
        cols               <- useMemo(()): _ =>
                                columns
        rows               <- useMemo(props.users.reuseByValue): users =>
                                val rows =
                                  users.toListOfViews.filter(row => props.filterRoles.contains_(row.get.role))
                                // for the data sharing table, sort by role so the support roles are last
                                props.mode match
                                  case Mode.DataSharing(_) => rows.sortBy(_.get.role)
                                  case _                   => rows
        overlayPanelRef    <- useOverlayPanelRef
        currentProgUserId  <- useStateView(none[ProgramUser.Id])
        createInviteStatus <- useStateView(CreateInviteStatus.Idle)
        tableState         <- useMemo(props.hiddenColumns): hiddenColumns =>
                                PartialTableState(
                                  columnVisibility = ColumnVisibility(
                                    hiddenColumns.map(_.id -> Visibility.Hidden).toMap
                                  )
                                )
        table              <- useReactTable(
                                TableOptions(
                                  cols,
                                  rows,
                                  getRowId = (row, _, _) => RowId(row.get.id.toString),
                                  enableSorting = true,
                                  meta = TableMeta(
                                    props.users,
                                    props.mode,
                                    isActive,
                                    overlayPanelRef,
                                    createInviteStatus,
                                    currentProgUserId,
                                    props.partnerLeads.orEmpty
                                  ),
                                  state = tableState
                                )
                              )
      } yield
        // Resolve the row on every render so the popup always holds a View built from the
        // current `props.users`. Falling back to the first row keeps the popup mounted, which
        // the overlay panel ref needs in order to be toggled from the row buttons.
        val popupProgUser: Option[View[ProgramUser]] =
          currentProgUserId.get
            .flatMap(id => rows.value.find(_.get.id === id))
            .orElse(rows.value.headOption)

        React.Fragment(
          PrimeTable(
            table,
            striped = true,
            compact = Compact.Very,
            emptyMessage = <.div("No users defined")
          ),
          popupProgUser.map(progUser =>
            InviteUserPopup(progUser, createInviteStatus, overlayPanelRef) // : VdomNode
          )
        )
    )
