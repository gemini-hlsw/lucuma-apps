// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.config

import cats.Eval
import cats.syntax.all.*
import crystal.react.View
import eu.timepit.refined.cats.given
import eu.timepit.refined.types.numeric.PosInt
import eu.timepit.refined.types.string.NonEmptyString
import explore.Icons
import explore.components.HelpIcon
import explore.components.ui.ExploreStyles
import explore.config.offsets.OffsetsButton
import explore.config.offsets.SegmentRow
import explore.config.offsets.SegmentRows
import explore.config.offsets.SequenceOffsets
import explore.config.offsets.TelescopeConfigEditorStyles
import explore.config.offsets.TelescopeConfigGeneratorEditor
import explore.config.offsets.TelescopeConfigGeneratorType
import explore.model.inputCodecs
import explore.utils.testId
import japgolly.scalajs.react.*
import japgolly.scalajs.react.vdom.html_<^.*
import lucuma.core.enums.*
import lucuma.core.util.Display
import lucuma.react.common.*
import lucuma.react.fa.FontAwesomeIcon
import lucuma.react.primereact.Button
import lucuma.react.primereact.PrimeStyles
import lucuma.react.primereact.ToggleButton
import lucuma.refined.*
import lucuma.schemas.model.ImagingPattern
import lucuma.ui.primereact.*
import lucuma.ui.primereact.given
import lucuma.ui.sequence.SequenceIcons
import lucuma.ui.sequence.SequenceStyles
import lucuma.ui.utils.*

import scala.util.Random

/**
 * Edits an imaging offset pattern as one row per segment, or summarizes it when two segments share
 * a generator. See ADR-0014.
 *
 * @param exposuresPerOffset
 *   `None` for modes where the exposures at each offset come from elsewhere
 * @param labelExtra
 *   shown after the title, such as the offsets plot button
 * @param segmentOffsets
 *   the positions of each segment, for the plot button of its row
 */
final case class ImagingPatternEditor(
  pattern:            View[ImagingPattern],
  roundUp:            View[Boolean],
  exposuresPerOffset: Option[View[PosInt]],
  readonly:           Boolean,
  labelExtra:         VdomNode = EmptyVdom,
  segmentOffsets:     Option[Eval[List[Option[SequenceOffsets]]]] = None,
  defaultRandomShape: RandomOffsetShape = RandomOffsetShape.Square
) extends ReactFnProps(ImagingPatternEditor)

object ImagingPatternEditor
    extends ReactFnComponent[ImagingPatternEditor](props =>
      for open <- useState(none[Int])
      yield
        given Display[OffsetPurpose] = Display.byShortName:
          case OffsetPurpose.Object => "Object"
          case OffsetPurpose.Sky    => "Sky"

        given Display[StepGuideState] = Display.byShortName:
          case StepGuideState.Enabled  => "Guided"
          case StepGuideState.Disabled => "Not guided"

        // A mode without exposures per offset takes one step at each offset.
        val perOffset: String = if props.exposuresPerOffset.isEmpty then "Steps" else "Exposures"

        def rowsEditor(rowsView: View[SegmentRows.Rows]): VdomNode =
          val rows: SegmentRows.Rows = rowsView.get

          // Seeded before the edit too, so a copy of a row gets the seed of its original.
          def edit(f: SegmentRows.Rows => SegmentRows.Rows): Callback =
            val seed = SegmentRows.seeded(Random.nextLong(SegmentRows.SeedBound))
            rowsView.mod(seed.andThen(f).andThen(seed))

          def id(i: Int, suffix: String): NonEmptyString =
            NonEmptyString.unsafeFrom(s"offset-segment-$i-$suffix")

          def iconButton(
            icon:    FontAwesomeIcon,
            tooltip: String,
            enabled: Boolean,
            onClick: Callback,
            tid:     String
          ) =
            Button(
              icon = icon,
              tooltip = tooltip,
              disabled = props.readonly || !enabled,
              text = true,
              severity = Button.Severity.Secondary,
              onClick = onClick
            ).mini.compact.withMods(testId := tid)

          def row(rowView: View[SegmentRow], i: Int): TagMod =
            val r: SegmentRow            = rowView.get
            val isOpen: Boolean          = open.value.contains(i)
            val summary: String          = r.summary(perOffset.toLowerCase)
            val toggle: Callback         = open.setState(Option.unless(isOpen)(i))
            val purposeLocked: Boolean   = SegmentRows.purposeLocked(rows, i)
            val closeAfter: Callback     = open.setState(none)
            val purposeLockedWhy: String =
              if rows.exists(_.isAll) then
                "Give the segment that takes all the positions a count to change this."
              else "A pattern needs an object segment."

            // Each cell is wrapped: a form field placed in the grid itself goes to the form's
            // own column.
            val fields: TagMod  = React.Fragment(
              <.div((^.title := purposeLockedWhy).when(purposeLocked && !props.readonly))(
                EnumDropdown[OffsetPurpose](
                  id = id(i, "purpose"),
                  value = r.purpose,
                  disabled = props.readonly || purposeLocked,
                  clazz = LucumaPrimeStyles.FormField,
                  onChange = p => edit(SegmentRows.setPurpose(i, p))
                )
              ),
              <.div(
                EnumDropdown[TelescopeConfigGeneratorType](
                  id = id(i, "type"),
                  value = TelescopeConfigGeneratorType.fromTelescopeConfigGenerator(r.generator),
                  // A sky segment without offsets can only come from the API, and is shown as is.
                  exclude =
                    if r.isObject || r.generator.isEmpty then Set.empty
                    else Set(TelescopeConfigGeneratorType.NoOffsets),
                  disabled = props.readonly,
                  clazz = LucumaPrimeStyles.FormField,
                  onChange = t => edit(SegmentRows.setType(i, t, props.defaultRandomShape))
                )
              ),
              <.div(
                if SegmentRows.soleObject(rows, i) then
                  FormInputTextView(
                    id = id(i, "count"),
                    value = rowView.zoom(SegmentRow.count),
                    codec = inputCodecs.ExposureCount,
                    placeholder = "all",
                    disabled = props.readonly
                  )
                else
                  FormInputTextView(
                    id = id(i, "count"),
                    value = rowView.zoom(SegmentRow.fixedCount),
                    codec = inputCodecs.PositiveInt,
                    disabled = props.readonly
                  )
              ),
              <.div(^.title := s"$perOffset at each offset of this segment")(
                FormInputTextView(
                  id = id(i, "exposures"),
                  value = rowView.zoom(SegmentRow.exposuresPerOffset),
                  codec = inputCodecs.ExposureCount,
                  placeholder =
                    props.exposuresPerOffset.filter(_ => r.isObject).fold("1")(_.get.toString),
                  disabled = props.readonly
                )
              ),
              <.div(
                if r.isExplicit then <.span(^.title := "Guiding is set on each offset", "—")
                else
                  ToggleButton(
                    onIcon = SequenceIcons.Crosshairs.addClass(SequenceStyles.StepGuided),
                    offIcon =
                      SequenceIcons.Crosshairs.addClass(TelescopeConfigEditorStyles.Unguided),
                    onLabel = "",
                    offLabel = "",
                    tooltip = Display[StepGuideState].shortName(r.guideState),
                    disabled = props.readonly,
                    text = true,
                    clazz = PrimeStyles.ButtonIconOnly |+| TelescopeConfigEditorStyles.ToggleButton,
                    checked = r.guideState === StepGuideState.Enabled,
                    onChange = b =>
                      rowView
                        .zoom(SegmentRow.guiding)
                        .set((if b then StepGuideState.Enabled else StepGuideState.Disabled).some)
                  ).mini.compact
              )
            )
            val actions: TagMod =
              <.div(
                props.segmentOffsets.map[VdomNode]:
                  OffsetsButton(none, none, _, (i + 1).some, r.generator.isDefined)
                ,
                iconButton(
                  Icons.AngleUp,
                  "Move up",
                  i > 0,
                  edit(SegmentRows.move(i, -1)) >> closeAfter,
                  "explore-offset-segment-up"
                ),
                iconButton(
                  Icons.AngleDown,
                  "Move down",
                  i < rows.length - 1,
                  edit(SegmentRows.move(i, 1)) >> closeAfter,
                  "explore-offset-segment-down"
                ),
                iconButton(
                  Icons.Clone,
                  "Duplicate segment",
                  SegmentRows.canDuplicate(rows, i),
                  edit(SegmentRows.duplicate(i)) >> closeAfter,
                  "explore-offset-segment-duplicate"
                ),
                iconButton(
                  Icons.Trash,
                  "Remove segment",
                  SegmentRows.canDelete(rows, i),
                  edit(SegmentRows.delete(i)) >> closeAfter,
                  "explore-offset-segment-remove"
                )
              )

            <.div(
              ExploreStyles.OffsetSegmentRow |+| ExploreStyles.OffsetSegmentRowOpen.when_(isOpen),
              testId := "explore-offset-segment-row"
            )(
              <.div(
                Button(
                  label = s"${i + 1}",
                  icon = if isOpen then Icons.ChevronDown else Icons.ChevronRight,
                  tooltip = "Segment settings",
                  text = true,
                  severity = Button.Severity.Secondary,
                  onClick = toggle
                ).mini.compact.withMods(testId := "explore-offset-segment-settings")
              ),
              <.span(
                ExploreStyles.OffsetSegmentSummary,
                ^.title := summary,
                ^.onClick --> toggle,
                summary
              ),
              actions,
              Option.when(isOpen):
                <.div(ExploreStyles.OffsetSegmentSettings)(
                  <.div(ExploreStyles.OffsetSegmentFields)(
                    <.span("Purpose"),
                    <.span("Positions from"),
                    <.label(^.htmlFor      := id(i, "count").value, "Count"),
                    <.label(
                      ^.htmlFor := id(i, "exposures").value,
                      ^.title   := s"$perOffset per offset",
                      if props.exposuresPerOffset.isEmpty then "Steps" else "Exp."
                    ),
                    <.span("Guide"),
                    fields
                  ),
                  TelescopeConfigGeneratorEditor(
                    id = id(i, "generator"),
                    label = EmptyVdom,
                    value = rowView.zoom(SegmentRow.generator),
                    showCenter = true,
                    readonly = props.readonly,
                    typeSelector = false,
                    explicitGuiding = SegmentRow.defaultGuiding(r.purpose),
                    defaultRandomShape = props.defaultRandomShape
                  )
                )
            )
          <.div(ExploreStyles.OffsetSegments)(
            rowsView.toNelOfViews.toList.zipWithIndex.map(row).toTagMod,
            <.div(ExploreStyles.OffsetSegmentsFooter)(
              Button(
                label = "Add segment",
                icon = Icons.New,
                disabled = props.readonly,
                text = true,
                severity = Button.Severity.Secondary,
                onClick = edit(SegmentRows.add) >> open.setState(rows.length.some)
              ).mini.compact.withMods(testId := "explore-offset-segment-add"),
              <.span(
                rows.toList
                  .indexWhere(_.isAll)
                  .some
                  .filter(_ >= 0)
                  .fold("Repeats in cycles until every filter has its exposures."): i =>
                    s"Segment ${i + 1} has no count: it takes every object position and the " +
                      "pattern runs once."
              )
            )
          )

        React.Fragment(
          // A click on the label would otherwise reach the button in labelExtra.
          <.label(
            ExploreStyles.ImagingPreImagingOffsetsLabel |+| ExploreStyles.OffsetPatternTitle,
            ^.onClick ==> (_.preventDefaultCB),
            "Offset Pattern",
            HelpIcon("configuration/imaging/offsets.md".refined),
            props.labelExtra
          ),
          props.pattern
            .zoom(SegmentRows.rows)
            .toOptionView
            .fold[VdomNode](
              <.div(ExploreStyles.ImagingPreImagingOffsetsLabel,
                    testId := "explore-imaging-pattern-summary"
              )(
                props.pattern.get.segments.toList
                  .map: s =>
                    val generator = props.pattern.get.generators.lift(s.generatorIdx).flatten
                    <.div(
                      SegmentRow(generator, s.purpose, s.count, s.guiding, s.exposuresPerOffset)
                        .summary(perOffset.toLowerCase, s.generatorIdx.some)
                    )
                  .toTagMod,
                <.div(
                  "Segments of this offset pattern share a generator. " +
                    "It can only be edited through the API."
                )
              )
            )(rowsEditor),
          props.exposuresPerOffset.map[VdomNode]: epo =>
            <.div(ExploreStyles.OffsetPatternExposures)(
              ImagingPatternEditor.exposuresPerOffsetInput(
                "exposures-per-offset".refined,
                epo,
                props.readonly,
                "Exposures per Offset (object default)"
              )
            ),
          <.div(ExploreStyles.ImagingPreImagingOffsetsLabel |+| ExploreStyles.OffsetRoundUp)(
            CheckboxView(
              id = "round-up".refined,
              value = props.roundUp,
              label = "Take extra exposures to complete the last position and repetition",
              disabled = props.readonly
            )
          )
        )
    ):
  def exposuresPerOffsetInput(
    id:                 NonEmptyString,
    exposuresPerOffset: View[PosInt],
    readonly:           Boolean,
    label:              String = "Exposures per Offset"
  ): VdomElement =
    FormInputTextView(
      id = id,
      label = React.Fragment(
        label,
        HelpIcon("configuration/imaging/exposures-per-offset.md".refined)
      ),
      value = exposuresPerOffset,
      codec = inputCodecs.PositiveInt,
      placeholder = "1",
      disabled = readonly
    )
