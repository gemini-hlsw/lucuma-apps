// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.config.offsets

import cats.data.NonEmptyList
import cats.syntax.eq.*
import crystal.react.*
import eu.timepit.refined.cats.given
import eu.timepit.refined.types.numeric.PosInt
import eu.timepit.refined.types.string.NonEmptyString
import explore.components.ui.ExploreStyles
import explore.model.display.given
import explore.model.inputCodecs
import japgolly.scalajs.react.*
import japgolly.scalajs.react.vdom.html_<^.*
import lucuma.core.enums.RandomOffsetShape
import lucuma.core.enums.StepGuideState
import lucuma.core.geom.OffsetGenerator
import lucuma.core.math.*
import lucuma.core.model.sequence.TelescopeConfig
import lucuma.core.model.sequence.TelescopeConfigSpec
import lucuma.react.common.*
import lucuma.react.primereact.Checkbox
import lucuma.schemas.model.TelescopeConfigGenerator
import lucuma.ui.primereact.*
import lucuma.ui.primereact.given
import monocle.Lens

/**
 * @param explicitGuiding
 *   the guide state of an offset added to an explicit list
 * @param defaultRandomShape
 *   the shape a new random generator starts with
 */
final case class TelescopeConfigGeneratorEditor(
  id:                 NonEmptyString,
  label:              VdomNode,
  value:              View[Option[TelescopeConfigGenerator]],
  showCenter:         Boolean,
  readonly:           Boolean,
  maxExplicit:        Int = Int.MaxValue,
  typeSelector:       Boolean = true,
  explicitGuiding:    StepGuideState = StepGuideState.Enabled,
  defaultRandomShape: RandomOffsetShape = RandomOffsetShape.Square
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

      val totalOpt: Option[View[Option[PosInt]]] =
        valueOpt.flatMap:
          _.zoom:
            TelescopeConfigGenerator.fromOffsetGenerator.andThen:
              TelescopeConfigGenerator.FromOffsetGenerator.count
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

      // Empty means as many positions as the sequence needs.
      val totalInput: Option[VdomNode] =
        totalOpt.map: total =>
          FormInputTextView(
            id = fieldId("total"),
            label = "Total offsets:",
            value = total,
            codec = inputCodecs.ExposureCount,
            disabled = props.readonly,
            placeholder = "As needed"
          )

      React.Fragment(
        Option.when(props.typeSelector):
          FormEnumDropdown[TelescopeConfigGeneratorType](
            id = fieldId("grid-type"),
            label = props.label,
            value = TelescopeConfigGeneratorType.fromTelescopeConfigGenerator(props.value.get),
            onChange = gt => props.value.set(gt.initWith(props.defaultRandomShape)),
            disabled = props.readonly
          )
        ,
        <.div(ExploreStyles.TelescopeConfigGeneratorOffsets)(
          explicitOpt.map: explicit =>
            TelescopeConfigsEditor(
              telescopeConfigs = explicit.zoom(TelescopeConfigGeneratorEditor.positions),
              maxOffsets = props.maxExplicit,
              readonly = props.readonly,
              idPrefix = props.id.value,
              newConfig = TelescopeConfigSpec.Default.copy(guiding = props.explicitGuiding)
            ),
          randomOpt.map { random =>
            React.Fragment(
              FormEnumDropdownView(
                id = fieldId("random-shape"),
                label = "Shape:",
                value = random.zoom(OffsetGenerator.Random.shape),
                disabled = props.readonly
              ),
              FormInputTextView(
                id = fieldId("random-size"),
                label = random.get.shape match
                  case RandomOffsetShape.Square => "Side:"
                  case RandomOffsetShape.Circle => "Diameter:"
                ,
                units = "\"",
                value = random.zoom(OffsetGenerator.Random.size),
                codec = inputCodecs.DecimalArcseconds,
                disabled = props.readonly,
                placeholder = "0.0"
              ),
              if props.showCenter then
                React.Fragment(
                  <.label(^.htmlFor := s"${fieldId("random-center").value}-p", "Center:"),
                  OffsetInput(
                    id = fieldId("random-center"),
                    offset = random.zoom(OffsetGenerator.Random.center),
                    readonly = props.readonly,
                    inputClass = LucumaPrimeStyles.FormField
                  )
                )
              else EmptyVdom,
              totalInput
            )
          },
          spiralOpt.map { spiral =>
            React.Fragment(
              FormInputTextView(
                id = fieldId("spiral-size"),
                label = "Size:",
                units = "\"",
                value = spiral.zoom(OffsetGenerator.Spiral.size),
                codec = inputCodecs.DecimalArcseconds,
                disabled = props.readonly,
                placeholder = "0.0"
              ),
              if props.showCenter then
                React.Fragment(
                  <.label(^.htmlFor := s"${fieldId("spiral-center").value}-p", "Center:"),
                  OffsetInput(
                    id = fieldId("spiral-center"),
                    offset = spiral.zoom(OffsetGenerator.Spiral.center),
                    readonly = props.readonly,
                    inputClass = LucumaPrimeStyles.FormField
                  )
                )
              else EmptyVdom,
              totalInput
            )
          },
          uniformOpt.map { uniform =>
            React.Fragment(
              <.label(^.htmlFor := s"${fieldId("uniform-corner-a").value}-p", "Corner A:"),
              OffsetInput(
                id = fieldId("uniform-corner-a"),
                offset = uniform.zoom(OffsetGenerator.Uniform.cornerA),
                readonly = props.readonly,
                inputClass = LucumaPrimeStyles.FormField
              ),
              <.label(^.htmlFor := s"${fieldId("uniform-corner-b").value}-p", "Corner B:"),
              OffsetInput(
                id = fieldId("uniform-corner-b"),
                offset = uniform.zoom(OffsetGenerator.Uniform.cornerB),
                readonly = props.readonly,
                inputClass = LucumaPrimeStyles.FormField
              ),
              totalInput
            )
          },
          fixedGridOpt.map { grid =>
            React.Fragment(
              FormInputTextView(
                id = fieldId("fixed-grid-rows"),
                label = "Rows:",
                value = grid.zoom(OffsetGenerator.FixedGrid.rows),
                codec = inputCodecs.FixedGridSize,
                disabled = props.readonly
              ),
              FormInputTextView(
                id = fieldId("fixed-grid-columns"),
                label = "Columns:",
                value = grid.zoom(OffsetGenerator.FixedGrid.columns),
                codec = inputCodecs.FixedGridSize,
                disabled = props.readonly
              ),
              FormInputTextView(
                id = fieldId("fixed-grid-step-p"),
                label = "Step p:",
                units = "\"",
                value = grid.zoom(OffsetGenerator.FixedGrid.stepP),
                codec = inputCodecs.PositiveArcseconds,
                disabled = props.readonly
              ),
              FormInputTextView(
                id = fieldId("fixed-grid-step-q"),
                label = "Step q:",
                units = "\"",
                value = grid.zoom(OffsetGenerator.FixedGrid.stepQ),
                codec = inputCodecs.PositiveArcseconds,
                disabled = props.readonly
              ),
              <.label(^.htmlFor := fieldId("fixed-grid-add-center").value, "Add center:"),
              // With odd rows and columns the center is already a grid position.
              Checkbox(
                id = fieldId("fixed-grid-add-center-box").value,
                inputId = fieldId("fixed-grid-add-center").value,
                checked = grid.get.addCenter,
                onChange = grid.zoom(OffsetGenerator.FixedGrid.addCenter).set,
                disabled = props.readonly ||
                  (grid.get.rows.value % 2 === 1 && grid.get.columns.value % 2 === 1)
              ),
              FormEnumDropdownView(
                id = fieldId("fixed-grid-order"),
                label = "Order:",
                value = grid.zoom(OffsetGenerator.FixedGrid.order),
                disabled = props.readonly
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
  private val positions: Lens[NonEmptyList[TelescopeConfig], NonEmptyList[TelescopeConfigSpec]] =
    Lens[NonEmptyList[TelescopeConfig], NonEmptyList[TelescopeConfigSpec]](
      _.map(tc => TelescopeConfigSpec(tc.offset, tc.guiding, None))
    )(specs => tcs => specs.map(s => TelescopeConfig(s.offset, s.guiding, tcs.head.purpose)))
