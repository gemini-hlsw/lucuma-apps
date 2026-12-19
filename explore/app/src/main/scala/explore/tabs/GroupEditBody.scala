// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.tabs

import cats.data.NonEmptySet
import cats.effect.IO
import cats.syntax.all.*
import clue.data.syntax.*
import crystal.react.hooks.*
import eu.timepit.refined.cats.given
import eu.timepit.refined.types.numeric.PosShort
import eu.timepit.refined.types.string.NonEmptyString
import explore.Icons
import explore.components.HelpIcon
import explore.components.ui.ExploreStyles
import explore.model.AppContext
import explore.model.Group
import explore.model.GroupProgressDisplay.*
import explore.model.GroupViolationDisplay.strictConfirmation
import explore.model.ProgramTimeRange
import explore.model.enums.GroupWarning
import explore.model.inputCodecs
import explore.model.reusability.given
import explore.model.syntax.all.*
import explore.services.OdbApi
import explore.syntax.ui.*
import japgolly.scalajs.react.*
import japgolly.scalajs.react.vdom.html_<^.*
import lucuma.core.model.group.GroupConstraints
import lucuma.core.optics.syntax.lens.*
import lucuma.core.util.CalculatedValue
import lucuma.core.util.Display
import lucuma.core.util.Enumerated
import lucuma.core.util.TimeSpan
import lucuma.react.*
import lucuma.react.common.*
import lucuma.react.primereact.*
import lucuma.react.primereact.tooltip.*
import lucuma.refined.*
import lucuma.schemas.ObservationDB.Types.AndGroupConstraintsInput
import lucuma.schemas.ObservationDB.Types.GroupConstraintsInput
import lucuma.schemas.ObservationDB.Types.GroupPropertiesInput
import lucuma.schemas.ObservationDB.Types.OrGroupConstraintsInput
import lucuma.schemas.odb.input.*
import lucuma.ui.components.TimeSpanView
import lucuma.ui.format.TimeSpanFormatter.HoursMinutesAbbreviation
import lucuma.ui.primereact.*
import lucuma.ui.primereact.given
import lucuma.ui.reusability.given
import lucuma.ui.undo.UndoSetter
import monocle.Lens

import scala.scalajs.js
import scala.scalajs.js.JSConverters.*

case class GroupEditBody(
  group:          UndoSetter[Group],
  warnings:       Option[NonEmptySet[GroupWarning]],
  elementsLength: Int,
  hasSubgroups:   Boolean,
  readonly:       Boolean,
  elements:       GroupPanel.Elements
) extends ReactFnProps(GroupEditBody):
  val timeEstimateRange: Option[CalculatedValue[Option[ProgramTimeRange]]] =
    group.get.timeEstimateRange

object GroupEditBody
    extends ReactFnComponent[GroupEditBody](props =>
      enum GroupEditType(val tag: String) derives Enumerated:
        case And extends GroupEditType("And")
        case Or  extends GroupEditType("Or")

      given Display[GroupEditType] = Display.byShortName(_.tag)

      // sc-7398 A new AND group has zero delays (immediate execution), as `createGroup` sets.
      val DefaultAnd: GroupConstraints.And =
        GroupConstraints.And.Default.copy(
          minimumInterval = TimeSpan.Zero.some,
          maximumInterval = TimeSpan.Zero.some
        )

      val DefaultOr: GroupConstraints.Or = GroupConstraints.Or(PosShort.unsafeFrom(1))

      val StrictTooltip: String =
        "When on, a missed interval stops scheduling until it is waived. When off, the miss is recorded and observing continues."

      // Total lenses onto each kind's constraints. The AND form is shown only for an AND group, and
      // the OR form only for an OR group, so the fallbacks are only seen if the group changes kind
      // under an edit (an undo, or another user's change). Setting one then converts the group, as
      // the ODB does when given constraints of the other kind.
      val andLens: Lens[Group, GroupConstraints.And] =
        Lens[Group, GroupConstraints.And](_.andConstraints.getOrElse(GroupConstraints.And.Default))(
          a => Group.constraints.replace(a)
        )

      val orLens: Lens[Group, GroupConstraints.Or] =
        Lens[Group, GroupConstraints.Or](g =>
          GroupConstraints.or.getOption(g.constraints).getOrElse(DefaultOr)
        )(o => Group.constraints.replace(o))

      val intervalsLens: Lens[Group, (Option[TimeSpan], Option[TimeSpan])] =
        andLens.andThen(
          GroupConstraints.And.minimumInterval.disjointZip(GroupConstraints.And.maximumInterval)
        )

      val sameNightAndMaxIntervalLens: Lens[Group, (Boolean, Option[TimeSpan])] =
        andLens.andThen(
          GroupConstraints.And.sameNight.disjointZip(GroupConstraints.And.maximumInterval)
        )

      // sameNight is mutually exclusive with maximumInterval and the observations per night limits.
      val sameNightAndExclusivesLens
        : Lens[Group, (Boolean, Option[TimeSpan], Option[PosShort], Option[PosShort])] =
        andLens.andThen(
          (GroupConstraints.And.sameNight,
           GroupConstraints.And.maximumInterval,
           GroupConstraints.And.minimumObservationsPerNight,
           GroupConstraints.And.maximumObservationsPerNight
          ).disjointZip
        )

      val obsPerNightLens: Lens[Group, (Option[PosShort], Option[PosShort])] =
        andLens.andThen(
          GroupConstraints.And.minimumObservationsPerNight
            .disjointZip(GroupConstraints.And.maximumObservationsPerNight)
        )

      def andProps(input: AndGroupConstraintsInput): GroupPropertiesInput =
        GroupPropertiesInput(constraints = GroupConstraintsInput.And(input).assign)

      def isIntervalError(min: Option[TimeSpan], max: TimeSpan, useMax: Boolean): Boolean =
        // If either is unset, the API is fine with it
        min.exists(m => useMax && (m > max))

      val intervalErrorString: NonEmptyString =
        "Mininum delay must be <= Maximum delay".refined

      def isObsPerNightError(min: Option[PosShort], max: Option[PosShort]): Boolean =
        (min, max).mapN(_.value > _.value).getOrElse(false)

      val obsPerNightErrorString: NonEmptyString =
        "Minimum number per night must be <= Maximum number per night".refined

      def groupModViewBase[A](
        group:  UndoSetter[Group],
        lens:   Lens[Group, A],
        prop:   A => GroupPropertiesInput,
        odbApi: OdbApi[IO]
      ) =
        props.group
          .undoableView(lens, a => odbApi.updateGroup(group.get.id, prop(a)))

      val group0 = props.group.get

      for
        ctx            <- useGivenContext(AppContext)
        editType       <- useStateView:
                            if group0.isAnd then GroupEditType.And else GroupEditType.Or
        _              <- useEffectWithDeps(props.group.get.isAnd): isAnd =>
                            editType.set(if isAnd then GroupEditType.And else GroupEditType.Or)
        // The last constraints of each kind, so that switching kinds and back restores them: the
        // ODB drops the old kind's settings when a group changes kind.
        lastAnd        <- useStateView(group0.andConstraints.getOrElse(DefaultAnd))
        lastOr         <-
          useStateView(GroupConstraints.or.getOption(group0.constraints).getOrElse(DefaultOr))
        _              <- useEffectWithDeps(props.group.get.constraints):
                            _.fold(lastAnd.set, lastOr.set)
        minIntervalV   <- useStateView(group0.andConstraints.flatMap(_.minimumInterval))
        maxIntervalV   <- useStateView(group0.andConstraints.flatMap(_.maximumInterval).orEmpty)
        useMaxInterval <- useStateView(group0.andConstraints.flatMap(_.maximumInterval).isDefined)
        _              <- useEffectWithDeps(props.group.get.andConstraints.flatMap(_.minimumInterval)): ots =>
                            minIntervalV.set(ots)
        _              <- useEffectWithDeps(props.group.get.andConstraints.flatMap(_.maximumInterval)): ots =>
                            ots.fold(useMaxInterval.set(false))(ts =>
                              maxIntervalV.set(ts) >> useMaxInterval.set(true)
                            )

        _                <-
          useEffectWithDeps((minIntervalV.get, maxIntervalV.get, useMaxInterval.get)):
            (min, max, useMax) =>
              val group                = props.group.get
              val optMax               = if useMax then max.some else none
              val (groupMin, groupMax) = intervalsLens.get(group)
              if (
                group.isAnd && !isIntervalError(min, max, useMax) &&
                (groupMin =!= min || groupMax =!= optMax)
              )
                groupModViewBase(
                  props.group,
                  intervalsLens,
                  (n, x) =>
                    andProps(
                      AndGroupConstraintsInput(
                        minimumInterval = n.map(_.toInput).orUnassign,
                        maximumInterval = x.map(_.toInput).orUnassign
                      )
                    ),
                  ctx.odbApi
                ).set((min, optMax))
              else Callback.empty
        nameDisplay      <- useState(group0.name)
        intervalError    <-
          useMemo((minIntervalV.get, maxIntervalV.get, useMaxInterval.get)): (min, max, useMax) =>
            Option.when(isIntervalError(min, max, useMax))(intervalErrorString).orUndefined
        minPerNightV     <-
          useStateView(group0.andConstraints.flatMap(_.minimumObservationsPerNight))
        maxPerNightV     <-
          useStateView(group0.andConstraints.flatMap(_.maximumObservationsPerNight))
        _                <-
          useEffectWithDeps(props.group.get.andConstraints.flatMap(_.minimumObservationsPerNight)):
            minPerNightV.set
        _                <-
          useEffectWithDeps(props.group.get.andConstraints.flatMap(_.maximumObservationsPerNight)):
            maxPerNightV.set
        // Both limits are sent together so the ODB never sees them out of order.
        _                <-
          useEffectWithDeps((minPerNightV.get, maxPerNightV.get)): (min, max) =>
            val group = props.group.get
            if (
              group.isAnd && !isObsPerNightError(min, max) &&
              obsPerNightLens.get(group) =!= ((min, max))
            )
              groupModViewBase(
                props.group,
                obsPerNightLens,
                (n, x) =>
                  andProps(
                    AndGroupConstraintsInput(
                      minimumObservationsPerNight = n.orUnassign,
                      maximumObservationsPerNight = x.orUnassign
                    )
                  ),
                ctx.odbApi
              ).set((min, max))
            else Callback.empty
        obsPerNightError <-
          useMemo((minPerNightV.get, maxPerNightV.get)): (min, max) =>
            Option.when(isObsPerNightError(min, max))(obsPerNightErrorString).orUndefined
      yield
        val group = props.group.get
        val isAnd = group.isAnd
        val andC  = andLens.get(group)

        val isDisabled: Boolean = props.readonly

        def groupModView[A](lens: Lens[Group, A], prop: A => GroupPropertiesInput) =
          groupModViewBase(props.group, lens, prop, ctx.odbApi)

        val minRequiredV = groupModView(
          orLens.andThen(GroupConstraints.Or.minimumRequired),
          m =>
            GroupPropertiesInput(constraints =
              GroupConstraintsInput.Or(OrGroupConstraintsInput(m)).assign
            )
        )
        val nameV        = groupModView(
          Group.name,
          n => GroupPropertiesInput(name = n.orUnassign)
        )
        val orderedV     =
          groupModView(
            andLens.andThen(GroupConstraints.And.ordered),
            o => andProps(AndGroupConstraintsInput(ordered = o.assign))
          )

        val sameNightV =
          groupModView(
            andLens.andThen(GroupConstraints.And.sameNight),
            sn => andProps(AndGroupConstraintsInput(sameNight = sn.assign))
          )

        val sameNightAndMaxIntervalV =
          groupModView(
            sameNightAndMaxIntervalLens,
            (sn, mi) =>
              andProps(
                AndGroupConstraintsInput(
                  sameNight = sn.assign,
                  maximumInterval = mi.map(_.toInput).orUnassign
                )
              )
          )

        val sameNightAndExclusivesV =
          groupModView(
            sameNightAndExclusivesLens,
            (sn, mi, minN, maxN) =>
              andProps(
                AndGroupConstraintsInput(
                  sameNight = sn.assign,
                  maximumInterval = mi.map(_.toInput).orUnassign,
                  minimumObservationsPerNight = minN.orUnassign,
                  maximumObservationsPerNight = maxN.orUnassign
                )
              )
          )

        val strictV =
          groupModView(
            andLens.andThen(GroupConstraints.And.strictIntervals),
            s => andProps(AndGroupConstraintsInput(strictIntervals = s.assign))
          )

        // Turning strict on makes the group's permitted interval misses block it, so the user is
        // shown them and confirms first. Waived and acknowledged misses aren't permitted ones.
        def setStrict(on: Boolean): Callback =
          val misses = if on then group.currentProgress.foldMap(_.permitted) else Nil
          if misses.isEmpty then strictV.set(on)
          else
            ConfirmDialog.confirmDialog(
              message = <.div(
                <.div(strictConfirmation(misses.length)),
                <.ul(
                  misses.toTagMod(using
                    v => <.li(props.elements.viewOf(group, v).message(props.elements.label))
                  )
                )
              ),
              header = "Make intervals strict",
              acceptLabel = "Make strict",
              rejectLabel = "Cancel",
              position = DialogPosition.Top,
              accept = strictV.set(true),
              acceptClass = PrimeStyles.ButtonSmall,
              rejectClass = PrimeStyles.ButtonSmall
            )

        // The misses that turning strict on would list may be out of date while the progress is
        // being recalculated.
        val progressStale: Boolean = group.progress.exists(_.isStale)

        // Every field of the new kind is sent, so that switching kinds (and undoing a switch)
        // restores them all.
        val constraintsV =
          groupModView(
            Group.constraints,
            c => GroupPropertiesInput(constraints = c.toInput.assign)
          )

        // Switching kinds restores the last constraints of the new kind, adjusted for what may
        // have changed meanwhile: elements may have left an OR group, subgroups (which can't have
        // per-night limits) may have been added, and sameNight excludes maximumInterval.
        def setForEditType(t: GroupEditType): Callback =
          if t === GroupEditType.And then
            val restored   = lastAnd.get
            val perNightOk =
              if props.hasSubgroups then
                restored
                  .copy(minimumObservationsPerNight = none, maximumObservationsPerNight = none)
              else restored
            val newAnd     =
              if perNightOk.sameNight then perNightOk.copy(maximumInterval = none)
              else perNightOk
            constraintsV.set(newAnd)
          else
            val n = lastOr.get.minimumRequired.value.toInt.min(props.elementsLength).max(1)
            constraintsV.set(GroupConstraints.Or(PosShort.unsafeFrom(n.toShort)))

        val changeGroupTypeButtons =
          <.div(ExploreStyles.GroupChangeButtons)(
            SelectButtonEnumView(
              "groupType".refined,
              editType,
              label = "Type",
              disabled = isDisabled,
              itemTemplate = _.value match
                case GroupEditType.And => <.span("AND (Scheduling)")
                case GroupEditType.Or  => <.span("OR (Choose ", <.i("n"), ")")
              ,
              onChange = setForEditType
            )
          )

        val note =
          <.div(ExploreStyles.GroupEditNote)(
            Icons.Note,
            if isAnd then
              <.div(
                "The scheduler will respect any absolute timing constraints each individual observation may have, but also apply any relative timing constraints between them as specified here."
              )
            else
              <.div(
                "The scheduler will select only ",
                <.i("n"),
                " of the observations in this group, respecting any timing constraints the individual observations may have. Once they have been started, no others in the group will be considered for future scheduling."
              )
          )

        val selectGroupForm =
          <.div(ExploreStyles.GroupTypeSelect)(
            changeGroupTypeButtons,
            note
          )

        val nameForm = <.div(
          LucumaPrimeStyles.FormColumnCompact,
          FormInputText(
            id = "nameInput".refined,
            label = "Name",
            value = nameDisplay.value.fold(js.undefined)(_.value),
            disabled = isDisabled,
            onChange = e => nameDisplay.setState(NonEmptyString.from(e.target.value).toOption),
            onBlur = e => nameV.set(NonEmptyString.from(e.target.value).toOption)
          )
        )

        val minRequiredForm = <.div(
          "Observe ",
          InputNumber(
            "minRequiredInput",
            placeholder = "1",
            value = minRequiredV.get.value,
            // An empty group has nothing to choose from, so there's nothing to edit.
            disabled = isDisabled || props.elementsLength === 0,
            min = 1,
            max = props.elementsLength,
            size = minRequiredV.get.value.toString.length,
            onValueChange = e =>
              // Clamp to [1, elementsLength]. Clearing the input sets it to 1.
              val newMin = e.valueOption.fold(1)(v => v.toInt.min(props.elementsLength).max(1))
              PosShort.from(newMin.toShort).toOption.foldMap(minRequiredV.set)
          ),
          s" of ${props.elementsLength} observations/subgroups"
        )

        val orderForm = <.div(
          <.div(
            CheckboxView(
              id = "orderedCheck".refined,
              value = orderedV,
              label = "Ordered",
              disabled = isDisabled
            )
          ),
          <.div(
            <.div(
              LucumaPrimeStyles.CheckboxWithLabel,
              Checkbox(
                id = "same-night-check",
                checked = andC.sameNight,
                onChange = sn =>
                  if sn then
                    sameNightAndExclusivesV.set((true, none, none, none)) >>
                      minPerNightV.set(none) >>
                      maxPerNightV.set(none)
                  else sameNightV.set(false),
                disabled = isDisabled
              ),
              <.label(^.htmlFor := "same-night-check", "Same Night")
            )
          )
        )

        val obsPerNightTooltip: js.UndefOr[String] =
          Option
            .when(props.hasSubgroups)(
              "Number / Night can't be set for a group that contains subgroups."
            )
            .orUndefined

        val delaysForm = <.div(
          ExploreStyles.GroupDelaysForm,
          FormTimeSpanInput(
            value = minIntervalV.withNoneAsEmpty,
            id = "minDelay".refined,
            label = "Minimum delay",
            min = TimeSpan.Zero,
            disabled = isDisabled,
            error = intervalError.value
          ),
          Checkbox(
            id = "useMaxDelay",
            checked = useMaxInterval.get,
            onChange = useMax =>
              if useMax && andC.sameNight then
                sameNightAndMaxIntervalV.set((false, maxIntervalV.get.some))
              else useMaxInterval.set(useMax),
            disabled = isDisabled
          ),
          FormTimeSpanInput(
            value = maxIntervalV,
            id = "maxDelay".refined,
            label = "Maximum delay",
            min = TimeSpan.Zero,
            disabled = isDisabled || !useMaxInterval.get,
            error = intervalError.value,
            clazz = if useMaxInterval.get then Css.Empty else ExploreStyles.Hidden
          ),
          Checkbox(
            id = "strict-intervals-check",
            checked = andC.strictIntervals,
            onChange = setStrict,
            disabled = isDisabled || (!andC.strictIntervals && progressStale),
            tooltip = StrictTooltip,
            tooltipOptions = DefaultTooltipOptions
          ),
          <.label(LucumaPrimeStyles.FormFieldLabel, ^.htmlFor := "strict-intervals-check", "Strict")
            .withTooltip(content = StrictTooltip, position = Tooltip.Position.Top),
          // sameNight is mutually exclusive with the observations per night limits.
          <.div(ExploreStyles.GroupObsPerNightForm)(
            FormInputTextView(
              id = "minObsPerNight".refined,
              value = minPerNightV,
              codec = inputCodecs.PositiveShortOptional,
              disabled = isDisabled || props.hasSubgroups,
              error = obsPerNightError.value,
              tooltip = obsPerNightTooltip,
              tooltipOptions = DefaultTooltipOptions
            ),
            FormLabel(htmlFor = "minObsPerNight".refined)("≤ Number / Night ≤"),
            FormInputTextView(
              id = "maxObsPerNight".refined,
              value = maxPerNightV,
              codec = inputCodecs.PositiveShortOptional,
              disabled = isDisabled || props.hasSubgroups,
              error = obsPerNightError.value,
              tooltip = obsPerNightTooltip,
              tooltipOptions = DefaultTooltipOptions
            )
          ).unless(andC.sameNight)
        )

        val plannedTime =
          props.timeEstimateRange.flatMap: cvter =>
            val staleTooltip = cvter.staleTooltip
            val staleClass   = cvter.staleClass
            cvter.value.map: timeEstimateRange =>
              React.Fragment(
                Divider(clazz = ExploreStyles.GroupDivider),
                <.div(ExploreStyles.GroupPlannedTime)(
                  if timeEstimateRange.maximum === timeEstimateRange.minimum then
                    React.Fragment(
                      FormLabel(htmlFor = "plannedTime".refined)("Planned Time"),
                      TimeSpanView(timeEstimateRange.maximum.value, tooltip = staleTooltip)
                        .withMods(^.id := "plannedTime", staleClass)
                    )
                  else
                    React.Fragment(
                      FormLabel(htmlFor = "maxPlannedTime".refined)("Maximum Planned Time"),
                      TimeSpanView(timeEstimateRange.maximum.value, tooltip = staleTooltip)
                        .withMods(^.id := "maxPlannedTime", staleClass),
                      FormLabel(htmlFor = "minPlannedTime".refined)("Minimum Planned Time"),
                      TimeSpanView(timeEstimateRange.minimum.value, tooltip = staleTooltip)
                        .withMods(^.id := "minPlannedTime", staleClass)
                    )
                )
              )

        val groupTypeSpecificForms =
          if isAnd then <.div(ExploreStyles.GroupForm)(nameForm, orderForm, delaysForm)
          else <.div(ExploreStyles.GroupForm)(nameForm, minRequiredForm)

        React.Fragment(
          <.div(ExploreStyles.GroupEditTile)(
            selectGroupForm,
            groupTypeSpecificForms,
            plannedTime,
            props.warnings.map: nes =>
              <.div(
                ExploreStyles.GroupWarnings,
                nes.toList
                  .toTagMod(using
                    w =>
                      Message(id = s"${group.id}-${w.shortMsg}",
                              text = w.longMsg,
                              severity = Message.Severity.Warning
                      )
                  )
              )
          )
        )
    )

case class GroupEditTitle(
  group:          UndoSetter[Group],
  elementsLength: Int
) extends ReactFnProps(GroupEditTitle):
  val timeEstimateRange: Option[CalculatedValue[Option[ProgramTimeRange]]] =
    group.get.timeEstimateRange

object GroupEditTitle
    extends ReactFnComponent[GroupEditTitle](props =>
      def makeTitle(
        group:             Group,
        timeEstimateRange: Option[CalculatedValue[Option[ProgramTimeRange]]],
        elementsLength:    Int
      ) =
        val timeStr: VdomNode  = timeEstimateRange.flatMap: cvter =>
          cvter.value.map: timeEstimateRange =>
            val str =
              if timeEstimateRange.maximum === timeEstimateRange.minimum then
                HoursMinutesAbbreviation.format(timeEstimateRange.maximum.value)
              else
                s"${HoursMinutesAbbreviation.format(timeEstimateRange.maximum.value)} max - ${HoursMinutesAbbreviation
                    .format(timeEstimateRange.minimum.value)} min"
            <.span(s", $str", ExploreStyles.GroupEditTitleTimes, cvter.staleClass)
        val andOrStr: VdomNode =
          if group.isAnd then
            if group.andConstraints.exists(_.ordered) then "Ordered" else "Any order"
          else s"Choose ${group.minimumRequired.fold(1)(_.value.toInt)} of ${elementsLength}"

        <.span(
          ExploreStyles.GroupEditHelpIcon,
          HelpIcon("scheduling/groups.md".refined).unless(group.system),
          "(",
          andOrStr,
          timeStr,
          ")"
        )

      makeTitle(props.group.get, props.timeEstimateRange, props.elementsLength)
    )
