// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.config

import cats.data.NonEmptyList
import cats.syntax.all.*
import clue.data.syntax.*
import crystal.react.View
import eu.timepit.refined.cats.given
import eu.timepit.refined.types.numeric.PosInt
import explore.common.Aligner
import explore.components.*
import explore.components.ui.ExploreStyles
import explore.config.offsets.OffsetPresetsHeader
import explore.config.offsets.TelescopeConfigEditorRow
import explore.config.offsets.TelescopeConfigEditorStyles
import explore.config.offsets.TelescopeConfigsEditor
import explore.model.formats.durationMs
import explore.model.inputCodecs
import explore.syntax.ui.*
import japgolly.scalajs.react.*
import japgolly.scalajs.react.vdom.html_<^.*
import lucuma.core.enums.GmosNodAndShufflePreset
import lucuma.core.model.sequence.TelescopeConfigSpec
import lucuma.core.util.TimeSpan
import lucuma.react.common.*
import lucuma.refined.*
import lucuma.schemas.ObservationDB.Types.GmosNodAndShuffleConfigInput
import lucuma.schemas.model.GmosNodAndShuffleOption
import lucuma.schemas.odb.input.*
import lucuma.ui.primereact.*
import lucuma.ui.primereact.given
import lucuma.ui.syntax.all.given

/**
 * The nod & shuffle settings of a GMOS observing mode, shared by every mode with the option. The
 * modes differ in the nod `presets` they offer.
 *
 * `linkedTimes` is there with a time and count exposure time mode, which sets the time of a whole
 * step: the time per position and the cycles are then edited through it, and the step follows.
 * `adjustedFrom` is that time, where the step does not last it.
 */
case class GmosNodAndShuffleFields(
  nodAndShuffle:            Aligner[GmosNodAndShuffleOption, GmosNodAndShuffleConfigInput],
  linkedTimes:              Option[View[GmosNodAndShuffleOption]],
  adjustedFrom:             Option[TimeSpan],
  presets:                  NonEmptyList[GmosNodAndShufflePreset],
  disabled:                 Boolean,
  showCustomization:        Boolean,
  allowRevertCustomization: Boolean
) extends ReactFnProps(GmosNodAndShuffleFields)

object GmosNodAndShuffleFields
    extends ReactFnComponent[GmosNodAndShuffleFields](props =>
      val option: GmosNodAndShuffleOption = props.nodAndShuffle.get

      // A preset sets both nod positions, so they are sent together.
      val positions: View[GmosNodAndShuffleOption] =
        props.nodAndShuffle.viewMod: ns =>
          GmosNodAndShuffleConfigInput.explicitTelescopeConfigA
            .replace(ns.explicitTelescopeConfigA.map(_.toInput).orUnassign)
            .andThen:
              GmosNodAndShuffleConfigInput.explicitTelescopeConfigB
                .replace(ns.explicitTelescopeConfigB.map(_.toInput).orUnassign)

      val telescopeConfigA: View[TelescopeConfigSpec] =
        props.nodAndShuffle
          .zoom(
            GmosNodAndShuffleOption.explicitTelescopeConfigA,
            GmosNodAndShuffleConfigInput.explicitTelescopeConfigA.modify
          )
          .view(_.map(_.toInput).orUnassign)
          .removeOptionality(option.defaultTelescopeConfigA)

      val telescopeConfigB: View[TelescopeConfigSpec] =
        props.nodAndShuffle
          .zoom(
            GmosNodAndShuffleOption.explicitTelescopeConfigB,
            GmosNodAndShuffleConfigInput.explicitTelescopeConfigB.modify
          )
          .view(_.map(_.toInput).orUnassign)
          .removeOptionality(option.defaultTelescopeConfigB)

      val useElectronicOffsetting: View[Boolean] =
        props.nodAndShuffle
          .zoom(
            GmosNodAndShuffleOption.explicitUseElectronicOffsetting,
            GmosNodAndShuffleConfigInput.explicitUseElectronicOffsetting.modify
          )
          .view(_.orUnassign)
          .withDefault(option.defaultUseElectronicOffsetting)
          .removeOptionality(option.defaultUseElectronicOffsetting)

      val shuffleOffset: View[Option[PosInt]] =
        props.nodAndShuffle
          .zoom(
            GmosNodAndShuffleOption.explicitShuffleOffset,
            GmosNodAndShuffleConfigInput.explicitShuffleOffset.modify
          )
          .view(_.orUnassign)

      val timePerPosition: View[Option[TimeSpan]] =
        props.linkedTimes.fold(
          props.nodAndShuffle
            .zoom(
              GmosNodAndShuffleOption.explicitTimePerPosition,
              GmosNodAndShuffleConfigInput.explicitTimePerPosition.modify
            )
            .view(_.map(_.toInput).orUnassign)
        ):
          _.zoom(_.explicitTimePerPosition): edit =>
            linked => linked.withLinkedTimePerPosition(edit(linked.explicitTimePerPosition))

      val shuffleCycles: View[Option[PosInt]] =
        props.linkedTimes.fold(
          props.nodAndShuffle
            .zoom(
              GmosNodAndShuffleOption.explicitShuffleCycles,
              GmosNodAndShuffleConfigInput.explicitShuffleCycles.modify
            )
            .view(_.orUnassign)
        ):
          _.zoom(_.explicitShuffleCycles): edit =>
            linked => linked.withLinkedShuffleCycles(edit(linked.explicitShuffleCycles))

      // Linked to a step time, the time per position that is not set is the one the step yields.
      val defaultTimePerPosition: TimeSpan =
        if props.linkedTimes.isDefined && option.explicitTimePerPosition.isEmpty then
          option.timePerPosition
        else option.defaultTimePerPosition

      val activePreset: Option[GmosNodAndShufflePreset] = option.preset(props.presets)

      def seconds(time: TimeSpan): String = durationMs.reverseGet(time)

      // A row of the offsets editor, with the name of the position where the row number goes.
      def position(name: String, id: String, config: View[TelescopeConfigSpec]): VdomNode =
        <.div(TelescopeConfigEditorStyles.ListItem)(
          <.label(^.htmlFor := s"$id-0-p")(s"$name:"),
          TelescopeConfigEditorRow(
            telescopeConfig = config,
            idx = 0,
            idPrefix = id,
            pEnabled = true,
            remove = Callback.empty,
            readonly = props.disabled
          )
        )

      <.div(
        ExploreStyles.AcquisitionCustomizationGrid,
        <.div(
          LucumaPrimeStyles.FormColumnCompact,
          // Laid out as the spatial offsets editor is: its header over its rows.
          <.div(
            LucumaPrimeStyles.FormColumnCompact,
            ExploreStyles.SlitTelescopeConfigEditor,
            ExploreStyles.SlitTelescopeConfigEditorInline
          )(
            OffsetPresetsHeader(
              id = "nod-and-shuffle-preset".refined,
              helpId = "configuration/gmos/nod-and-shuffle.md".refined,
              presets = props.presets.filter(option.offers),
              label = _.shortName,
              activePreset = activePreset,
              onSelect = _.foldMap(preset => positions.mod(_.withPreset(preset))),
              disabled = props.disabled,
              // A preset is a supported choice: only hand-edited positions are flagged.
              showRevert = activePreset.isEmpty && props.showCustomization,
              onRevert = positions.mod(_.withDefaultPositions),
              title = "Nod"
            ),
            <.div(TelescopeConfigEditorStyles.List)(
              <.div(TelescopeConfigEditorStyles.ListRows)(
                VdomStyle("gridAutoRows") := s"minmax(${TelescopeConfigsEditor.RowHeight}px, auto)"
              )(
                position("A", "nod-and-shuffle-a", telescopeConfigA),
                position("B", "nod-and-shuffle-b", telescopeConfigB)
              )
            )
          ),
          CheckboxView(
            id = "nod-and-shuffle-electronic-offsetting".refined,
            value = useElectronicOffsetting,
            label = "Electronic offsetting",
            disabled = props.disabled
          )
        ),
        <.div(
          LucumaPrimeStyles.FormColumnCompact,
          CustomizableInputTextOptional(
            id = "nod-and-shuffle-offset".refined,
            value = shuffleOffset,
            codec = inputCodecs.ExposureCount,
            label = "Shuffle Offset",
            defaultValue = option.defaultShuffleOffset,
            units = "rows".some,
            disabled = props.disabled,
            showCustomization = props.showCustomization,
            allowRevertCustomization = props.allowRevertCustomization
          ),
          CustomizableInputTextOptional(
            id = "nod-and-shuffle-time-per-position".refined,
            value = timePerPosition,
            codec = inputCodecs.PositiveSecondsOptional,
            label = "Time per Position",
            defaultValue = defaultTimePerPosition,
            units = "s".some,
            disabled = props.disabled,
            showCustomization = props.showCustomization,
            allowRevertCustomization = props.allowRevertCustomization
          ),
          CustomizableInputTextOptional(
            id = "nod-and-shuffle-cycles".refined,
            value = shuffleCycles,
            codec = inputCodecs.ExposureCount,
            label = "Cycles",
            defaultValue = option.defaultShuffleCycles,
            units = none,
            disabled = props.disabled,
            showCustomization = props.showCustomization,
            allowRevertCustomization = props.allowRevertCustomization
          ),
          // A time and count exposure time mode sets the step, and the time per position follows.
          FormLabel(htmlFor = "nod-and-shuffle-step".refined)("Step"),
          <.label(
            ^.id := "nod-and-shuffle-step",
            ExploreStyles.FormValue,
            s"${seconds(option.stepTime)} s (${option.shuffleCycles} × ${seconds(option.timePerPosition)} s × 2)"
          ),
          props.adjustedFrom.map: asked =>
            React.Fragment(
              <.span,
              <.label(ExploreStyles.FormValue, s"(Adjusted from ${seconds(asked)} s)")
            )
        )
      )
    )
