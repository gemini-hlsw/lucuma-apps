// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.tabs

import cats.data.NonEmptySet
import cats.effect.IO
import cats.syntax.all.*
import clue.data.syntax.*
import crystal.react.hooks.*
import eu.timepit.refined.cats.given
import eu.timepit.refined.numeric.NonNegative
import eu.timepit.refined.types.numeric.NonNegShort
import eu.timepit.refined.types.numeric.PosShort
import eu.timepit.refined.types.string.NonEmptyString
import explore.Icons
import explore.components.HelpIcon
import explore.components.ui.ExploreStyles
import explore.model.AppContext
import explore.model.Group
import explore.model.ProgramTimeRange
import explore.model.enums.GroupWarning
import explore.model.inputCodecs
import explore.services.OdbApi
import explore.syntax.ui.*
import japgolly.scalajs.react.*
import japgolly.scalajs.react.vdom.html_<^.*
import lucuma.core.optics.syntax.lens.*
import lucuma.core.util.CalculatedValue
import lucuma.core.util.Display
import lucuma.core.util.Enumerated
import lucuma.core.util.TimeSpan
import lucuma.react.*
import lucuma.react.common.*
import lucuma.react.primereact.*
import lucuma.refined.*
import lucuma.schemas.ObservationDB.Types.GroupPropertiesInput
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
  readonly:       Boolean
) extends ReactFnProps(GroupEditBody):
  val timeEstimateRange: Option[CalculatedValue[Option[ProgramTimeRange]]] =
    group.get.timeEstimateRange

object GroupEditBody
    extends ReactFnComponent[GroupEditBody](props =>
      enum GroupEditType(val tag: String) derives Enumerated:
        case And extends GroupEditType("And")
        case Or  extends GroupEditType("Or")

      given Display[GroupEditType] = Display.byShortName(_.tag)

      val intervalsLens: Lens[Group, (Option[TimeSpan], Option[TimeSpan])] =
        Group.minimumInterval.disjointZip(Group.maximumInterval)

      val sameNightAndMaxIntervalLens: Lens[Group, (Boolean, Option[TimeSpan])] =
        Group.sameNight.disjointZip(Group.maximumInterval)

      // sameNight is mutually exclusive with maximumInterval and the observations per night limits.
      val sameNightAndExclusivesLens
        : Lens[Group, (Boolean, Option[TimeSpan], Option[PosShort], Option[PosShort])] =
        (Group.sameNight,
         Group.maximumInterval,
         Group.minimumObservationsPerNight,
         Group.maximumObservationsPerNight
        ).disjointZip

      val obsPerNightLens: Lens[Group, (Option[PosShort], Option[PosShort])] =
        Group.minimumObservationsPerNight.disjointZip(Group.maximumObservationsPerNight)

      val minRequiredAndIntervalsLens
        : Lens[Group, (Option[NonNegShort], Option[TimeSpan], Option[TimeSpan])] =
        (Group.minimumRequired, Group.minimumInterval, Group.maximumInterval).disjointZip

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

      for
        ctx            <- useGivenContext(AppContext)
        editType       <- useStateView:
                            if props.group.get.isAnd then GroupEditType.And else GroupEditType.Or
        minIntervalV   <- useStateView(props.group.get.minimumInterval)
        maxIntervalV   <- useStateView(props.group.get.maximumInterval.orEmpty)
        useMaxInterval <- useStateView(props.group.get.maximumInterval.isDefined)
        _              <- useEffectWithDeps(props.group.get.minimumInterval): ots =>
                            minIntervalV.set(ots)
        _              <- useEffectWithDeps(props.group.get.maximumInterval): ots =>
                            ots.fold(useMaxInterval.set(false))(ts =>
                              maxIntervalV.set(ts) >> useMaxInterval.set(true)
                            )

        _                <-
          useEffectWithDeps((minIntervalV.get, maxIntervalV.get, useMaxInterval.get)):
            (min, max, useMax) =>
              val optMax = if useMax then max.some else none
              if (
                !isIntervalError(min, max, useMax) &&
                (props.group.get.minimumInterval =!= min || props.group.get.maximumInterval =!= optMax)
              )
                groupModViewBase(
                  props.group,
                  intervalsLens,
                  (n, x) =>
                    GroupPropertiesInput(
                      minimumInterval = n.map(_.toInput).orUnassign,
                      maximumInterval = x.map(_.toInput).orUnassign
                    ),
                  ctx.odbApi
                ).set((min, optMax))
              else Callback.empty
        nameDisplay      <- useState(props.group.get.name)
        intervalError    <-
          useMemo((minIntervalV.get, maxIntervalV.get, useMaxInterval.get)): (min, max, useMax) =>
            Option.when(isIntervalError(min, max, useMax))(intervalErrorString).orUndefined
        minPerNightV     <- useStateView(props.group.get.minimumObservationsPerNight)
        maxPerNightV     <- useStateView(props.group.get.maximumObservationsPerNight)
        _                <- useEffectWithDeps(props.group.get.minimumObservationsPerNight):
                              minPerNightV.set
        _                <- useEffectWithDeps(props.group.get.maximumObservationsPerNight):
                              maxPerNightV.set
        // Both limits are sent together so the ODB never sees them out of order.
        _                <-
          useEffectWithDeps((minPerNightV.get, maxPerNightV.get)): (min, max) =>
            if (
              !isObsPerNightError(min, max) &&
              (props.group.get.minimumObservationsPerNight =!= min ||
                props.group.get.maximumObservationsPerNight =!= max)
            )
              groupModViewBase(
                props.group,
                obsPerNightLens,
                (n, x) =>
                  GroupPropertiesInput(
                    minimumObservationsPerNight = n.orUnassign,
                    maximumObservationsPerNight = x.orUnassign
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

        val isDisabled: Boolean = props.readonly

        def groupModView[A](lens: Lens[Group, A], prop: A => GroupPropertiesInput) =
          groupModViewBase(props.group, lens, prop, ctx.odbApi)

        val minRequiredV = groupModView(
          Group.minimumRequired,
          m => GroupPropertiesInput(minimumRequired = m.orUnassign)
        )
        val nameV        = groupModView(
          Group.name,
          n => GroupPropertiesInput(name = n.orUnassign)
        )
        val orderedV     =
          groupModView(Group.ordered, o => GroupPropertiesInput(ordered = o.assign))

        val sameNightV =
          groupModView(Group.sameNight, sn => GroupPropertiesInput(sameNight = sn.assign))

        val sameNightAndMaxIntervalV =
          groupModView(
            sameNightAndMaxIntervalLens,
            (sn, mi) =>
              GroupPropertiesInput(sameNight = sn.assign,
                                   maximumInterval = mi.map(_.toInput).orUnassign
              )
          )

        val sameNightAndExclusivesV =
          groupModView(
            sameNightAndExclusivesLens,
            (sn, mi, minN, maxN) =>
              GroupPropertiesInput(
                sameNight = sn.assign,
                maximumInterval = mi.map(_.toInput).orUnassign,
                minimumObservationsPerNight = minN.orUnassign,
                maximumObservationsPerNight = maxN.orUnassign
              )
          )

        val minRequiredAndIntervalsV =
          groupModView(
            minRequiredAndIntervalsLens,
            (r, n, x) =>
              GroupPropertiesInput(minimumRequired = r.orUnassign,
                                   minimumInterval = n.map(_.toInput).orUnassign,
                                   maximumInterval = x.map(_.toInput).orUnassign
              )
          )

        // sc-7398 When switching to And, default the maximumInterval to zero (immediate execution).
        // But, if there is a minimumInterval set, it can be no less than the minimumInterval.
        // Also when switching to AND, if there isn't already a minimumInterval, set it to zero
        // instead of null.
        // sc-7039 sameNight and maximumInterval are mutually exclusive, so when switching to AND
        // with sameNight enabled we must leave maximumInterval as null.
        def setForEditType(t: GroupEditType): Callback =
          if t === GroupEditType.And then
            val newMin = minIntervalV.get.orEmpty
            val newMax = Option.unless(group.sameNight)(newMin.max(maxIntervalV.get))
            minRequiredAndIntervalsV.set(none, newMin.some, newMax)
          else minRequiredV.set(NonNegShort.from(1).toOption)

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
            value = minRequiredV.get.fold(js.undefined)(_.value),
            // An empty group has nothing to choose from, so there's nothing to edit.
            disabled = isDisabled || props.elementsLength === 0,
            min = 1,
            max = props.elementsLength,
            size = minRequiredV.get.fold(js.undefined)(_.toString.length),
            onValueChange = e =>
              // Clamp to [1, elementsLength]. Note that clearing the input must not result in an
              // unset minimumRequired, which would turn the group into an AND group.
              val newMin = e.valueOption
                .map(v => v.toInt.min(props.elementsLength).max(1))
                .orElse(1.some)
                .flatMap(v => NonNegShort.from(v.toShort).toOption)
              minRequiredV.set(newMin)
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
                checked = group.sameNight,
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
              if useMax && group.sameNight then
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
          ).unless(group.sameNight)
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
          if group.isAnd then if group.ordered then "Ordered" else "Any order"
          else
            s"Choose ${group.minimumRequired.getOrElse(1.refined[NonNegative])} of ${elementsLength}"

        <.span(
          ExploreStyles.GroupEditHelpIcon,
          HelpIcon("scheduling/groups.md".refined).unless(group.system),
          "(",
          andOrStr,
          timeStr,
          ")"
        )

      for ctx <- useGivenContext(AppContext)
      yield makeTitle(props.group.get, props.timeEstimateRange, props.elementsLength)
    )
