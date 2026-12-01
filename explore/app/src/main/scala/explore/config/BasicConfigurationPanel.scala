// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.config

import cats.data.EitherNec
import cats.data.NonEmptyList
import cats.effect.IO
import cats.syntax.all.*
import clue.data.syntax.*
import crystal.Pot
import crystal.react.*
import crystal.react.hooks.*
import explore.Icons
import explore.common.UserPreferencesQueries.GlobalUserPreferences
import explore.components.HelpIcon
import explore.components.ui.ExploreStyles
import explore.model.AltairControls
import explore.model.AppContext
import explore.model.GlobalPreferences
import explore.model.Observation
import explore.model.ScienceRequirements
import explore.model.ScienceRequirements.Imaging
import explore.model.ScienceRequirements.Spectroscopy
import explore.model.display.given
import explore.model.enums.ConfigurationMode
import explore.model.enums.ExposureTimeModeType
import explore.model.enums.PosAngleOptions
import explore.model.enums.Visible
import explore.model.enums.WavelengthUnits
import explore.model.itc.ItcTarget
import explore.model.itc.ItcTargetProblem
import explore.model.syntax.all.*
import explore.modes.AdaptiveOpticsFilter
import explore.modes.AltairModeRows
import explore.modes.ConfigSelection
import explore.modes.ScienceModes
import explore.utils.testId
import japgolly.scalajs.react.*
import japgolly.scalajs.react.vdom.html_<^.*
import lucuma.core.enums.AltairMode
import lucuma.core.enums.CalibrationRole
import lucuma.core.enums.ImagingCapability
import lucuma.core.enums.Instrument
import lucuma.core.enums.ScienceMode
import lucuma.core.enums.Site
import lucuma.core.enums.VisitorObservingModeType
import lucuma.core.math.Coordinates
import lucuma.core.model.ConstraintSet
import lucuma.core.model.ExposureTimeMode
import lucuma.core.model.User
import lucuma.core.util.Enumerated
import lucuma.core.util.NewBoolean
import lucuma.core.util.Timestamp
import lucuma.itc.AltairParameters
import lucuma.react.common.ReactFnProps
import lucuma.react.fa.FontAwesomeIcon
import lucuma.react.primereact.Button
import lucuma.refined.*
import lucuma.schemas.ObservationDB.Types.*
import lucuma.schemas.model.BasicConfiguration
import lucuma.schemas.model.CentralWavelength
import lucuma.schemas.model.ObservingMode
import lucuma.schemas.odb.input.*
import lucuma.ui.LucumaIcons
import lucuma.ui.primereact.*
import lucuma.ui.primereact.given
import lucuma.ui.reusability.given
import lucuma.ui.syntax.all.given
import lucuma.ui.syntax.effect.*
import monocle.Lens
import org.typelevel.log4cats.Logger

case class BasicConfigurationPanel(
  userId:              Option[User.Id],
  obsId:               Observation.Id,
  requirementsView:    View[ScienceRequirements],
  selectedConfig:      View[ConfigSelection],
  constraints:         ConstraintSet,
  itcTargets:          EitherNec[ItcTargetProblem, NonEmptyList[ItcTarget]],
  baseCoordinates:     Option[Coordinates],
  calibrationRole:     Option[CalibrationRole],
  createConfig:        (ObservingModeInput, PosAngleOptions, Option[AltairMode]) => IO[
    Unit
  ], // Creation of alien visitors is done modally
  confMatrix:          ScienceModes,
  customSedTimestamps: List[Timestamp],
  readonly:            Boolean,
  units:               WavelengthUnits,
  globalPreferences:   View[GlobalPreferences],
  targetView:          View[Option[ItcTarget]],
  altairParams:        Pot[Map[AltairMode, AltairParameters]]
) extends ReactFnProps(BasicConfigurationPanel.component):
  private def tableFilters(
    lens:  Lens[GlobalPreferences, Visible],
    store: (User.Id, Visible) => IO[Unit]
  )(using Logger[IO]): View[Visible] =
    globalPreferences
      .zoom(lens)
      .withOnMod(v => userId.traverse_(store(_, v)).runAsync)

private object BasicConfigurationPanel:
  private type Props = BasicConfigurationPanel

  private object Creating extends NewBoolean

  private val component =
    ScalaFnComponent[Props]: props =>
      for
        ctx                     <- useContext(AppContext.ctx)
        configModeType          <- useStateView[ConfigurationMode](ConfigurationMode.Spectroscopy)
        _                       <- useEffectWithDeps(props.requirementsView.get.scienceModeType): modeType =>
                                     configModeType.mod: current =>
                                       // Visitor and exchange modes have no backing science mode.
                                       if current === ConfigurationMode.Visitor ||
                                         current === ConfigurationMode.Keck ||
                                         current === ConfigurationMode.Subaru
                                       then current
                                       else ConfigurationMode.fromScienceMode(modeType)
        creating                <- useStateView(Creating(false))
        imagingCap              <- useStateView(none[ImagingCapability])
        // Instrument filters for the tables. Kept per mode, since each mode offers a
        // different set of instruments.
        specInstrumentFilter    <- useStateView(none[Instrument])
        imagingInstrumentFilter <- useStateView(none[Instrument])
        // AO filter for the tables, shared by both modes. It starts on the selection's Altair mode
        // and widens to it when a configuration is selected from outside the table (e.g. a
        // reverted one). Changing the filter drops the selections it hides.
        aoFilter                <-
          useStateView(AdaptiveOpticsFilter.forMode(props.selectedConfig.get.altairMode))
        _                       <- useEffectWithDeps(props.selectedConfig.get.altairMode): mode =>
                                     Callback.when(mode.exists(m => !aoFilter.get.admits(m.some)))(
                                       aoFilter.set(AdaptiveOpticsFilter.forMode(mode))
                                     )
        exposureTimeModeType    <- useStateView(
                                     props.requirementsView.get.exposureTimeMode
                                       .map(ExposureTimeModeType.fromExposureTimeMode)
                                       .getOrElse(ExposureTimeModeType.SignalToNoise)
                                   )
        // Local preview state for alien visitors.
        alienVisitor            <- useStateView(AlienVisitorState.Empty)
        // Local preview state for Keck/Subaru exchange modes.
        keckExchange            <- useStateView(ObservingMode.KeckExchange.Default)
        subaruExchange          <- useStateView(ObservingMode.SubaruExchange.Default)
      yield
        import ctx.given

        val etm: Option[ExposureTimeMode] = props.requirementsView.get.exposureTimeMode
        val isVisitor                     = props.selectedConfig.get.isVisitor
        val isAlienVisitor                = configModeType.get === ConfigurationMode.Visitor
        val isKeck                        = configModeType.get === ConfigurationMode.Keck
        val isSubaru                      = configModeType.get === ConfigurationMode.Subaru
        val isExchange                    = isKeck || isSubaru
        val visitorEtmOk                  =
          !isVisitor || exposureTimeModeType.get === ExposureTimeModeType.TimeAndCount
        val alienVisitorState             = alienVisitor.get

        val visitorMode: Option[VisitorObservingModeType] = alienVisitorState.site.map:
          case Site.GN => VisitorObservingModeType.VisitorNorth
          case Site.GS => VisitorObservingModeType.VisitorSouth

        // for alien visitors mode we get the config from a temporary state until saved.
        val alienVisitorConfig: Option[BasicConfiguration.Visitor] =
          (visitorMode,
           alienVisitorState.centralWavelength,
           alienVisitorState.agsDiameter,
           alienVisitorState.scienceFovDiameter
          ).mapN: (mode, cw, ags, fov) =>
            BasicConfiguration.Visitor(mode, CentralWavelength(cw), ags, fov)

        val alienInput: Option[ObservingModeInput] =
          (alienVisitorConfig, alienVisitorState.name, alienVisitorState.totalRequestTime).mapN:
            (visitor, name, totalTime) =>
              ObservingModeInput.Visitor:
                VisitorInput(
                  mode = visitor.mode.assign,
                  centralWavelength = visitor.centralWavelength.value.toInput.assign,
                  agsDiameter = visitor.agsDiameter.toInput.assign,
                  scienceFovDiameter = visitor.scienceFovDiameter.toInput.assign,
                  name = name.assign,
                  totalRequestTime = totalTime.toInput.assign
                )

        // For spec/imaging, the configuration comes from the table selection.
        val selectedBasicConfig: Option[BasicConfiguration] =
          props.selectedConfig.get.toBasicConfiguration()

        // An NGS/LGS row selection is retained (with its old ITC result) while the table's guide
        // star search reruns, but it can't be accepted until the search validates the mode.
        // LGS+P1 needs no guide star, so it doesn't wait.
        val awaitingAltairGuideStar: Boolean =
          props.selectedConfig.get.altairMode.exists(AltairModeRows.GuideStarAltairModes.contains_)
            && props.altairParams.isPending

        val canAccept: Boolean =
          if isAlienVisitor then alienInput.isDefined
          // Exchange modes are seeded from a Default, so all fields are always present.
          else if isExchange then true
          else props.selectedConfig.get.canAccept(etm) && visitorEtmOk && !awaitingAltairGuideStar

        val acceptAction: IO[Unit] =
          if isAlienVisitor then
            (alienInput, alienVisitorConfig)
              .mapN: (input, bc) =>
                props.createConfig(input, bc.obsModeType.defaultPosAngleOptions, none)
              .getOrElse(IO.unit)
          else if isKeck then
            val mode = keckExchange.get
            props.createConfig(ObservingModeInput.Exchange(mode.toInput),
                               mode.obsModeType.defaultPosAngleOptions,
                               none
            )
          else if isSubaru then
            val mode = subaruExchange.get
            props.createConfig(ObservingModeInput.Exchange(mode.toInput),
                               mode.obsModeType.defaultPosAngleOptions,
                               none
            )
          else
            selectedBasicConfig
              .map: bc =>
                props.createConfig(
                  bc.toInput,
                  bc.obsModeType.defaultPosAngleOptions,
                  props.selectedConfig.get.altairMode
                )
              .getOrElse(IO.unit)

        val spectroscopyView: ViewOpt[Spectroscopy] = props.requirementsView
          .zoom(ScienceRequirements.spectroscopy)

        val imagingView: ViewOpt[Imaging] = props.requirementsView
          .zoom(ScienceRequirements.imaging)

        val exposureTimeView = props.requirementsView
          .zoom(ScienceRequirements.exposureTimeMode)

        val isNotTimeAndCount =
          exposureTimeModeType.get =!= ExposureTimeModeType.TimeAndCount

        // The selector can be on Time and Count before the requirements hold a value for it.
        val hasTimeAndCount: Boolean =
          etm
            .map(ExposureTimeModeType.fromExposureTimeMode)
            .contains_(ExposureTimeModeType.TimeAndCount)

        // wavelength has to be handled special for spectroscopy because you can't select a row without a wavelength.
        // Without an exposure time mode the ITC can't run, so no row can be accepted either.
        val requirementsDone: Boolean =
          !spectroscopyView.get.exists(_.wavelength.isEmpty) && etm.isDefined

        val rowSelected: Boolean = props.selectedConfig.get.nonEmpty

        // Why the last step can't be taken.
        val blocker: Option[String] =
          if (isAlienVisitor || isExchange || !requirementsDone || !rowSelected) none
          else if (
            props.selectedConfig.get.hasItcErrors || props.selectedConfig.get.isMissingSomeItc
          )
            "ITC issues must be fixed.".some
          else if (props.selectedConfig.get.hasPendingItc)
            "Waiting for ITC result...".some
          else if (awaitingAltairGuideStar)
            AltairControls.AwaitingAltairGuideStarMessage.some
          else if (props.selectedConfig.get.isVisitor && isNotTimeAndCount)
            "Use Time and Count mode for Visitor instruments.".some
          else if (isVisitor && !hasTimeAndCount)
            "Enter the exposure time and count.".some
          else none

        // Accepteance workflow steps
        val steps: Option[NonEmptyList[(ConfigurationStep, Boolean)]] =
          if (isExchange) none
          else if (isAlienVisitor)
            NonEmptyList
              .of(ConfigurationStep.Details -> canAccept, ConfigurationStep.Accept -> false)
              .some
          else
            NonEmptyList
              .of(ConfigurationStep.Requirements -> requirementsDone,
                  ConfigurationStep.SelectRow    -> rowSelected,
                  ConfigurationStep.Accept       -> false
              )
              .some

        def switchMode(modeType: ConfigurationMode): Callback =
          modeType match
            case ConfigurationMode.Spectroscopy                                                =>
              props.requirementsView
                .zoom(ScienceRequirements.scienceMode)
                .set(ScienceRequirements.Spectroscopy.Default.asLeft)
            case ConfigurationMode.Imaging                                                     =>
              props.requirementsView
                .zoom(ScienceRequirements.scienceMode)
                .set(ScienceRequirements.Imaging.Default.asRight)
            case ConfigurationMode.Visitor | ConfigurationMode.Keck | ConfigurationMode.Subaru =>
              Callback.empty

        val buttonIcon: FontAwesomeIcon =
          if (creating.get.value) Icons.Spinner.withSpin(true)
          else LucumaIcons.Gears

        val modeDropdown: VdomNode =
          FormEnumDropdownView(
            id = "configuration-mode".refined,
            label = React.Fragment("Mode", HelpIcon("configuration/mode.md".refined)),
            value = configModeType.withOnMod(switchMode),
            disabled = props.readonly,
            modifiers = List(testId := "explore-config-mode")
          )

        def instrumentFilterDropdown(
          filter:    View[Option[Instrument]],
          available: Set[Instrument]
        ): VdomNode =
          FormEnumDropdownOptionalView(
            id = "configuration-instrument".refined,
            label = "Instrument",
            placeholder = "All",
            value = filter,
            exclude = Enumerated[Instrument].all.toSet -- available,
            disabled = props.readonly,
            modifiers = List(testId := "explore-config-instrument")
          )

        <.div(
          ExploreStyles.BasicConfigurationGrid,
          ExploreStyles.BasicConfigurationGridVisitor.when(isAlienVisitor || isExchange)
        )(
          if isAlienVisitor then
            <.div(ExploreStyles.VisitorBasicArea)(
              <.div(LucumaPrimeStyles.FormColumnCompact)(modeDropdown),
              AlienVisitorConfigEditor(
                state = alienVisitor,
                readonly = props.readonly,
                units = props.units
              )
            )
          else if isKeck then
            <.div(ExploreStyles.VisitorBasicArea)(
              <.div(LucumaPrimeStyles.FormColumnCompact)(modeDropdown),
              KeckExchangeConfigEditor(keckExchange, props.readonly)
            )
          else if isSubaru then
            <.div(ExploreStyles.VisitorBasicArea)(
              <.div(LucumaPrimeStyles.FormColumnCompact)(modeDropdown),
              SubaruExchangeConfigEditor(subaruExchange, props.readonly)
            )
          else
            React.Fragment(
              <.div(
                ExploreStyles.BasicConfigurationForm,
                modeDropdown,
                spectroscopyView.mapValue: _ =>
                  instrumentFilterDropdown(specInstrumentFilter,
                                           props.confMatrix.spectroscopy.instruments
                  ),
                imagingView.mapValue: _ =>
                  instrumentFilterDropdown(imagingInstrumentFilter,
                                           props.confMatrix.imaging.instruments
                  ),
                FormEnumDropdownView(
                  id = "configuration-adaptive-optics".refined,
                  label = "Adaptive Optics",
                  value = aoFilter,
                  disabled = props.readonly,
                  modifiers = List(testId := "explore-config-ao-filter")
                ),
                spectroscopyView.mapValue: s =>
                  SpectroscopyConfigurationPanel(
                    props.selectedConfig.get.headOption.map(_.instrument),
                    exposureTimeView,
                    exposureTimeModeType,
                    s,
                    props.readonly,
                    props.units,
                    props.calibrationRole
                  ),
                imagingView.mapValue: s =>
                  ImagingConfigurationPanel(
                    props.selectedConfig.get.headOption.map(_.instrument),
                    exposureTimeView,
                    exposureTimeModeType,
                    s,
                    imagingCap,
                    props.readonly,
                    props.units,
                    props.calibrationRole
                  )
              ),
              spectroscopyView
                .mapValue(s =>
                  SpectroscopyModesTable(
                    props.userId,
                    props.selectedConfig,
                    exposureTimeView.get,
                    s.get,
                    props.constraints,
                    props.itcTargets,
                    props.baseCoordinates,
                    props.confMatrix.spectroscopy,
                    props.customSedTimestamps,
                    props.units,
                    specInstrumentFilter.get,
                    props.tableFilters(
                      GlobalPreferences.spectroscopyModesTableFilters,
                      (uid, v) =>
                        GlobalUserPreferences.storeTableFilterPreferences[IO](
                          uid,
                          spectroscopyModesTableFilters = v.some
                        )
                    ),
                    aoFilter.get,
                    props.altairParams
                  )
                ),
              imagingView.mapValue(s =>
                ImagingModesTable(
                  props.userId,
                  props.selectedConfig,
                  exposureTimeView.get,
                  s.get,
                  props.confMatrix.imaging,
                  props.constraints,
                  props.itcTargets,
                  props.baseCoordinates,
                  props.customSedTimestamps,
                  props.units,
                  props.targetView,
                  imagingCap.get,
                  imagingInstrumentFilter.get,
                  props.tableFilters(
                    GlobalPreferences.imagingModesTableFilters,
                    (uid, v) =>
                      GlobalUserPreferences.storeTableFilterPreferences[IO](
                        uid,
                        imagingModesTableFilters = v.some
                      )
                  ),
                  aoFilter.get,
                  props.altairParams
                )
              )
            )
          ,
          <.div(ExploreStyles.BasicConfigurationButtons)(
            steps.map(ConfigurationSteps(_, blocker)),
            Button(
              "Accept Configuration",
              icon = buttonIcon,
              disabled = creating.get.value || !canAccept,
              severity = Button.Severity.Primary,
              onClick = acceptAction.switching(creating.async, Creating(_)).runAsync
            ).compact.small.withMods(testId := "explore-config-accept")
          ).unless(props.readonly)
        )
