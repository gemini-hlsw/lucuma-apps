// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.config.offsets

import cats.data.NonEmptyList
import crystal.react.*
import eu.timepit.refined.types.string.NonEmptyString
import explore.components.ui.ExploreStyles
import explore.model.ExploreModelValidators
import explore.model.inputCodecs
import japgolly.scalajs.react.*
import japgolly.scalajs.react.vdom.html_<^.*
import lucuma.core.geom.OffsetGenerator
import lucuma.core.math.*
import lucuma.core.model.sequence.TelescopeConfig
import lucuma.core.model.sequence.TelescopeConfigSpec
import lucuma.react.common.*
import lucuma.refined.*
import lucuma.schemas.model.TelescopeConfigGenerator
import lucuma.ui.input.InputCodec
import lucuma.ui.primereact.*
import lucuma.ui.primereact.given
import monocle.Lens

final case class TelescopeConfigGeneratorEditor(
  id:          NonEmptyString,
  label:       VdomNode,
  value:       View[Option[TelescopeConfigGenerator]],
  showCenter:  Boolean,
  readonly:    Boolean,
  maxExplicit: Int = Int.MaxValue
) extends ReactFnProps(TelescopeConfigGeneratorEditor)

object TelescopeConfigGeneratorEditor
    extends ReactFnComponent[TelescopeConfigGeneratorEditor]({ props =>
      val valueOpt: Option[View[TelescopeConfigGenerator]] = props.value.toOptionView

      val explicitOpt: Option[View[NonEmptyList[TelescopeConfig]]] =
        valueOpt.flatMap:
          _.zoom:
            TelescopeConfigGenerator.enumerated.andThen(TelescopeConfigGenerator.Enumerated.values)
          .toOptionView
      val offsetGeneratorOpt: Option[View[OffsetGenerator]]        =
        valueOpt.flatMap:
          _.zoom:
            TelescopeConfigGenerator.fromOffsetGenerator.andThen:
              TelescopeConfigGenerator.FromOffsetGenerator.offsetGenerator
          .toOptionView

      val randomOpt: Option[View[OffsetGenerator.Random]]       =
        offsetGeneratorOpt.flatMap(_.zoom(OffsetGenerator.random).toOptionView)
      val spiralOpt: Option[View[OffsetGenerator.Spiral]]       =
        offsetGeneratorOpt.flatMap(_.zoom(OffsetGenerator.spiral).toOptionView)
      val uniformOpt: Option[View[OffsetGenerator.Uniform]]     =
        offsetGeneratorOpt.flatMap(_.zoom(OffsetGenerator.uniform).toOptionView)
      val fixedGridOpt: Option[View[OffsetGenerator.FixedGrid]] =
        offsetGeneratorOpt.flatMap(_.zoom(OffsetGenerator.fixedGrid).toOptionView)

      def fieldId(suffix: String): NonEmptyString =
        NonEmptyString.unsafeFrom(s"${props.id.value}-$suffix")

      React.Fragment(
        FormEnumDropdown[TelescopeConfigGeneratorType](
          id = "grid-type".refined,
          label = props.label,
          value = TelescopeConfigGeneratorType.fromTelescopeConfigGenerator(props.value.get),
          onChange = gt => props.value.set(gt.init),
          disabled = props.readonly
        ),
        <.div(ExploreStyles.TelescopeConfigGeneratorOffsets)(
          explicitOpt.map: explicit =>
            TelescopeConfigsEditor(
              telescopeConfigs = explicit.zoom(TelescopeConfigGeneratorEditor.positions),
              maxOffsets = props.maxExplicit,
              readonly = props.readonly,
              idPrefix = props.id.value
            ),
          randomOpt.map { random =>
            React.Fragment(
              FormInputTextView(
                id = "random-size".refined,
                label = "Size:",
                units = "\"",
                value = random.zoom(OffsetGenerator.Random.size),
                codec = inputCodecs.DecimalArcseconds,
                disabled = props.readonly,
                placeholder = "0.0"
              ),
              if props.showCenter then
                React.Fragment(
                  <.label(^.htmlFor := "random-center-p", "Center:"),
                  OffsetInput(
                    id = "random-center".refined,
                    offset = random.zoom(OffsetGenerator.Random.center),
                    readonly = props.readonly,
                    inputClass = LucumaPrimeStyles.FormField
                  )
                )
              else EmptyVdom
            )
          },
          spiralOpt.map { spiral =>
            React.Fragment(
              FormInputTextView(
                id = "spiral-size".refined,
                label = "Size:",
                units = "\"",
                value = spiral.zoom(OffsetGenerator.Spiral.size),
                codec = inputCodecs.DecimalArcseconds,
                disabled = props.readonly,
                placeholder = "0.0"
              ),
              if props.showCenter then
                React.Fragment(
                  <.label(^.htmlFor := "spiral-center-p", "Center:"),
                  OffsetInput(
                    id = "spiral-center".refined,
                    offset = spiral.zoom(OffsetGenerator.Spiral.center),
                    readonly = props.readonly,
                    inputClass = LucumaPrimeStyles.FormField
                  )
                )
              else EmptyVdom
            )
          },
          uniformOpt.map { uniform =>
            React.Fragment(
              <.label(^.htmlFor := "uniform-corner-a-p", "Corner A:"),
              OffsetInput(
                id = "uniform-corner-a".refined,
                offset = uniform.zoom(OffsetGenerator.Uniform.cornerA),
                readonly = props.readonly,
                inputClass = LucumaPrimeStyles.FormField
              ),
              <.label(^.htmlFor := "uniform-corner-b-p", "Corner B:"),
              OffsetInput(
                id = "uniform-corner-b".refined,
                offset = uniform.zoom(OffsetGenerator.Uniform.cornerB),
                readonly = props.readonly,
                inputClass = LucumaPrimeStyles.FormField
              )
            )
          },
          fixedGridOpt.map { grid =>
            React.Fragment(
              FormEnumDropdownView(
                id = fieldId("fixed-grid-shape"),
                label = "Shape:",
                value = grid.zoom(FixedGridLayout.fromFixedGrid),
                disabled = props.readonly
              ),
              FormInputTextView(
                id = fieldId("fixed-grid-step-p"),
                label = "Step p:",
                units = "\"",
                value = grid.zoom(OffsetGenerator.FixedGrid.stepP),
                codec = TelescopeConfigGeneratorEditor.stepCodec,
                disabled = props.readonly,
                placeholder = "0.0"
              ),
              FormInputTextView(
                id = fieldId("fixed-grid-step-q"),
                label = "Step q:",
                units = "\"",
                value = grid.zoom(OffsetGenerator.FixedGrid.stepQ),
                codec = TelescopeConfigGeneratorEditor.stepCodec,
                disabled = props.readonly,
                placeholder = "0.0"
              ),
              if props.showCenter then
                React.Fragment(
                  <.label(^.htmlFor := s"${fieldId("fixed-grid-center").value}-p", "Center:"),
                  OffsetInput(
                    id = fieldId("fixed-grid-center"),
                    offset = grid.zoom(OffsetGenerator.FixedGrid.center),
                    readonly = props.readonly,
                    inputClass = LucumaPrimeStyles.FormField
                  )
                )
              else EmptyVdom
            )
          }
        )
      )
    }):

  /**
   * Enumerated positions as the offsets editor sees them. An enumerated position takes its purpose
   * from its list (object or sky offsets), so the editor leaves it alone and it's kept on the way
   * back.
   */
  private val stepCodec: InputCodec[Angle] =
    inputCodecs.ifuArcseconds(ExploreModelValidators.positiveDecimalArcsecondsValidWedge)

  private val positions: Lens[NonEmptyList[TelescopeConfig], NonEmptyList[TelescopeConfigSpec]] =
    Lens[NonEmptyList[TelescopeConfig], NonEmptyList[TelescopeConfigSpec]](
      _.map(tc => TelescopeConfigSpec(tc.offset, tc.guiding, None))
    )(specs => tcs => specs.map(s => TelescopeConfig(s.offset, s.guiding, tcs.head.purpose)))
