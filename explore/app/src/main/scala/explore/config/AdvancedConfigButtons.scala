// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.config

import cats.effect.IO
import cats.syntax.all.*
import crystal.react.*
import crystal.react.hooks.*
import explore.Icons
import explore.components.ui.ExploreStyles
import explore.model.AppContext
import explore.utils.testId
import japgolly.scalajs.react.*
import japgolly.scalajs.react.vdom.html_<^.*
import lucuma.react.common.ReactFnComponent
import lucuma.react.common.ReactFnProps
import lucuma.react.primereact.Button
import lucuma.ui.primereact.*
import lucuma.ui.syntax.all.given
import lucuma.ui.syntax.effect.*

final case class AdvancedConfigButtons(
  editState:            View[ConfigEditState],
  isCustomized:         Boolean,
  revertConfig:         Option[IO[Unit]],
  revertCustomizations: Callback,
  sequenceChanged:      Callback,
  readonly:             Boolean,
  showAdvancedButton:   Boolean = true,
  showCustomizeButton:  Boolean = true // The "Advanced Customization" button
) extends ReactFnProps(AdvancedConfigButtons)

object AdvancedConfigButtons
    extends ReactFnComponent[AdvancedConfigButtons](props =>
      for
        _         <- useGivenContext(AppContext)
        reverting <- useStateView(false)
      yield
        if (props.readonly) EmptyVdom
        else
          <.div(
            ExploreStyles.AdvancedConfigurationButtons,
            props.revertConfig
              .map: revertConfig =>
                Button(
                  label = "Revert Configuration",
                  icon = Icons.ListIcon,
                  severity = Button.Severity.Secondary,
                  loading = reverting.get,
                  onClick =
                    props.sequenceChanged *> revertConfig.switching(reverting.async).runAsync
                ).compact.small
                  .withMods(testId := "explore-config-revert-configuration")
                  .unless(props.isCustomized)
              .whenDefined,
            Button(
              label = "Revert Customizations",
              icon = Icons.TrashUnstyled,
              severity = Button.Severity.Danger,
              onClick = props.sequenceChanged *> props.editState.set(ConfigEditState.View) >>
                props.revertCustomizations
            ).compact.small
              .withMods(testId := "explore-config-revert-customizations")
              .when(props.isCustomized),
            Button(
              label = "Customize",
              icon = Icons.Edit,
              severity = Button.Severity.Secondary,
              onClick = props.editState.set(ConfigEditState.SimpleEdit)
            ).compact.small
              .withMods(testId := "explore-config-customize")
              .when(props.editState.get === ConfigEditState.View && props.showCustomizeButton),
            Button(
              label = "Advanced Customization",
              icon = Icons.ExclamationTriangle.withClass(ExploreStyles.WarningIcon),
              severity = Button.Severity.Secondary,
              onClick = props.editState.set(ConfigEditState.AdvancedEdit)
            ).compact.small
              .withMods(testId := "explore-config-advanced-customization")
              .when(props.editState.get === ConfigEditState.SimpleEdit && props.showAdvancedButton)
          )
    )

// Use this only for testing for new modes
// gives you an escape hatch to revert the config
case class RollbackOnlyConfigButtons(revertConfig: IO[Unit])
    extends ReactFnProps(RollbackOnlyConfigButtons)

object RollbackOnlyConfigButtons
    extends ReactFnComponent[RollbackOnlyConfigButtons](props =>
      useStateView(ConfigEditState.View).map: editState =>
        AdvancedConfigButtons(
          editState = editState,
          isCustomized = false,
          revertConfig = props.revertConfig.some,
          revertCustomizations = Callback.empty,
          sequenceChanged = Callback.empty,
          readonly = false,
          showAdvancedButton = false,
          showCustomizeButton = false
        )
    )
