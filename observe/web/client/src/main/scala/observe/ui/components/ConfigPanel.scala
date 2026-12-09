// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package observe.ui.components

import cats.syntax.all.*
import coulomb.integrations.cats.all.given
import crystal.react.*
import crystal.react.hooks.*
import japgolly.scalajs.react.*
import japgolly.scalajs.react.vdom.html_<^.*
import lucuma.core.enums.SkyBackground
import lucuma.core.enums.WaterVapor
import lucuma.core.model.CloudExtinction
import lucuma.core.model.ImageQuality
import lucuma.core.model.validation.ModelValidators
import lucuma.core.refined.given
import lucuma.core.syntax.validation.*
import lucuma.core.validation.*
import lucuma.react.common.*
import lucuma.react.primereact.TooltipOptions
import lucuma.refined.*
import lucuma.ui.input.toCodec
import lucuma.ui.optics.*
import lucuma.ui.primereact.FormEnumDropdownOptionalView
import lucuma.ui.primereact.FormInputTextView
import lucuma.ui.primereact.given
import observe.model.*
import observe.ui.ObserveStyles
import observe.ui.model.AppContext
import observe.ui.services.ConfigApi

case class ConfigPanel(
  obsId:      Option[Observation.Id],
  observer:   Option[View[Option[Observer]]],
  operator:   View[Option[Operator]],
  conditions: View[CurrentConditions]
) extends ReactFnProps(ConfigPanel)

object ConfigPanel
    extends ReactFnComponent[ConfigPanel](props =>
      for
        ctx       <- useGivenContext(AppContext)
        configApi <- useContext(ConfigApi.ctx)
      yield
        val iq: View[Option[ImageQuality]] =
          props.conditions
            .zoom(CurrentConditions.iq)
            .withOnMod(_.map(configApi.setImageQuality).orEmpty.runAsync)

        val ce: View[Option[CloudExtinction]] =
          props.conditions
            .zoom(CurrentConditions.ce)
            .withOnMod(_.map(configApi.setCloudExtinction).orEmpty.runAsync)

        val wv: View[Option[WaterVapor]] =
          props.conditions
            .zoom(CurrentConditions.wv)
            .withOnMod(_.map(configApi.setWaterVapor).orEmpty.runAsync)

        val sb: View[Option[SkyBackground]] =
          props.conditions
            .zoom(CurrentConditions.sb)
            .withOnMod(_.map(configApi.setSkyBackground).orEmpty.runAsync)

        val op: View[Option[Operator]] =
          props.operator.withOnMod(configApi.setOperator(_).runAsync)

        <.div(ObserveStyles.ConfigSection)(
          <.div(ObserveStyles.ConditionsSection)(
            <.span(ObserveStyles.ConditionsLabel)("Current Conditions"),
            <.div(ObserveStyles.ImageQualityArea)(
              FormInputTextView(
                id = "imageQuality".refined,
                label = "IQ",
                value = iq,
                codec = ModelValidators.ImageQualityValidWedge.optional
                  .nonEmpty("Must not be empty".toEitherErrorsUnsafe)
                  .toCodec
                  .withDecimalMask(2, allowMinus = false),
                tooltipOptions = TooltipOptions.Top,
                units = "arcsec"
              )
            ),
            <.div(ObserveStyles.CloudExtinctionArea)(
              FormInputTextView(
                id = "cloudExtinction".refined,
                label = "CE",
                value = ce,
                codec = ModelValidators.CloudExtinctionValidWedge.optional
                  .nonEmpty("Must not be empty".toEitherErrorsUnsafe)
                  .toCodec
                  .withDecimalMask(2, allowMinus = false),
                tooltipOptions = TooltipOptions.Top,
                units = "mags"
              )
            ),
            <.div(ObserveStyles.WaterVaporArea)(
              FormEnumDropdownOptionalView(
                id = "waterVapor".refined,
                label = "WV",
                value = wv,
                showClear = false
              )
            ),
            <.div(ObserveStyles.SkyBackgroundArea)(
              FormEnumDropdownOptionalView(
                id = "skyBackground".refined,
                label = "BG",
                value = sb,
                showClear = false
              )
            )
          ),
          <.div(ObserveStyles.NamesSection)(
            <.div(ObserveStyles.OperatorArea)(
              FormInputTextView(
                id = "operator".refined,
                label = React.Fragment(
                  <.span(ObserveStyles.OnlyLargeScreens)("Operator"),
                  <.span(ObserveStyles.OnlySmallScreens)("Op")
                ),
                value = op,
                codec = InputValidSplitEpi
                  .fromIso(OptionNonEmptyStringIso.reverse)
                  .andThen(Operator.Value.reverse.option)
                  .toCodec
              )
            ),
            <.div(ObserveStyles.ObserverArea)(
              (props.obsId, props.observer).mapN: (obsId, observer) =>
                val obs: View[Option[Observer]] =
                  observer.withOnMod(configApi.setObserver(obsId, _).runAsync)

                FormInputTextView(
                  id = "observer".refined,
                  label = React.Fragment(
                    <.span(ObserveStyles.OnlyLargeScreens)("Observer"),
                    <.span(ObserveStyles.OnlySmallScreens)("Obs")
                  ),
                  value = obs,
                  codec = InputValidSplitEpi
                    .fromIso(OptionNonEmptyStringIso.reverse)
                    .andThen(Observer.Value.reverse.option)
                    .toCodec
                )
            )
          )
        )
    )
