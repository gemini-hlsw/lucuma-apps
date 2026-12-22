// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.config

import cats.Eq
import cats.MonadError
import cats.data.NonEmptyList
import cats.effect.IO
import cats.syntax.all.*
import clue.data.syntax.*
import crystal.react.View
import crystal.react.hooks.*
import explore.common.Aligner
import explore.components.*
import explore.components.ui.ExploreStyles
import explore.model.AppContext
import explore.model.ExposureTimeRules
import explore.model.Observation
import explore.model.display.given
import explore.model.enums.WavelengthUnits
import explore.model.reusability.given
import explore.syntax.ui.*
import japgolly.scalajs.react.*
import japgolly.scalajs.react.util.Effect
import japgolly.scalajs.react.vdom.html_<^.*
import lucuma.core.enums.*
import lucuma.core.model.ExposureTimeMode
import lucuma.core.model.Program
import lucuma.core.optics.syntax.lens.*
import lucuma.core.util.Display
import lucuma.core.util.Enumerated
import lucuma.react.common.ReactFnProps
import lucuma.refined.*
import lucuma.schemas.ObservationDB.Types.*
import lucuma.schemas.model.ImagingVariant
import lucuma.schemas.model.ObservingMode
import lucuma.schemas.odb.input.*
import lucuma.ui.optics.*
import lucuma.ui.primereact.*
import lucuma.ui.reusability.given
import lucuma.ui.syntax.all.given
import lucuma.ui.utils.given
import monocle.Lens
import org.typelevel.log4cats.Logger

object GmosImagingConfigPanel {
  sealed trait GmosImagingConfigPanel[T <: ObservingMode, Input]:
    def programId: Program.Id
    def obsId: Observation.Id
    def calibrationRole: Option[CalibrationRole]
    def observingMode: Aligner[T, Input]
    def requirementsExposureTimeMode: Option[ExposureTimeMode]
    def revertConfig: Option[IO[Unit]]
    def sequenceChanged: Callback
    def readonly: Boolean
    def units: WavelengthUnits
    def isStaff: Boolean
    def instrument = observingMode.get.instrument

  sealed abstract class GmosImagingConfigPanelBuilder[
    T <: ObservingMode,
    Input,
    Props <: GmosImagingConfigPanel[T, Input],
    ImagingFilter: Reusability: Eq,
    Filter: Enumerated: Display
  ] {
    protected type AA = Aligner[T, Input]

    inline protected def isCustomized(aligner: AA): Boolean = aligner.get.isCustomized

    protected def revertCustomizations(aligner: AA)(using
      MonadError[IO, Throwable],
      Effect.Dispatch[IO],
      Logger[IO]
    ): Callback

    protected def variant(aligner: AA)(using
      MonadError[IO, Throwable],
      Effect.Dispatch[IO],
      Logger[IO]
    ): View[ImagingVariant]

    protected def filters(aligner: AA)(using
      MonadError[IO, Throwable],
      Effect.Dispatch[IO],
      Logger[IO]
    ): View[NonEmptyList[ImagingFilter]]

    protected def explicitBinning(aligner: AA)(using
      MonadError[IO, Throwable],
      Effect.Dispatch[IO],
      Logger[IO]
    ): View[Option[GmosBinning]]

    protected def explicitReadModeGain(aligner: AA)(using
      MonadError[IO, Throwable],
      Effect.Dispatch[IO],
      Logger[IO]
    ): View[Option[(GmosAmpReadMode, GmosAmpGain)]]

    protected def explicitRoi(aligner: AA)(using
      MonadError[IO, Throwable],
      Effect.Dispatch[IO],
      Logger[IO]
    ): View[Option[GmosRoi]]

    protected def filtersLens: Lens[T, NonEmptyList[ImagingFilter]]
    protected def filtersFilterLens: Lens[ImagingFilter, Filter]
    protected def filtersEtmLens: Lens[ImagingFilter, ExposureTimeMode]
    protected def initialFiltersLens: Lens[T, NonEmptyList[ImagingFilter]]
    protected def filterTypeGetter: Filter => FilterType
    protected def defaultBinningLens: Lens[T, GmosBinning]
    protected def defaultReadModeGainLens: Lens[T, (GmosAmpReadMode, GmosAmpGain)]
    protected def defaultRoiLens: Lens[T, GmosRoi]

    protected def resolvedReadModeGainGetter: T => (GmosAmpReadMode, GmosAmpGain)
    protected def makeImagingFilter(filter: Filter, etm: ExposureTimeMode): ImagingFilter

    protected given Display[(GmosAmpReadMode, GmosAmpGain)] =
      Display.by( // Shortname is in lower case for some reason
        { case (r, g) => s"${r.longName}, ${g.shortName} Gain" },
        { case (r, g) => s"${r.longName}, ${g.longName} Gain" }
      )

    val component =
      ScalaFnComponent[Props]: props =>
        for {
          _         <- useGivenContext(AppContext)
          editState <- useStateView(ConfigEditState.View)
        } yield
          val disableAdvancedEdit: Boolean      =
            editState.get =!= ConfigEditState.AdvancedEdit || props.readonly
          val disableSimpleEdit: Boolean        =
            disableAdvancedEdit && editState.get =!= ConfigEditState.SimpleEdit
          val showCustomization: Boolean        = props.calibrationRole.isEmpty
          val allowRevertCustomization: Boolean = !props.readonly

          val defaultBinning: GmosBinning                          = defaultBinningLens.get(props.observingMode.get)
          val defaultReadModeGain: (GmosAmpReadMode, GmosAmpGain)  =
            defaultReadModeGainLens.get(props.observingMode.get)
          val defaultRoi: GmosRoi                                  = defaultRoiLens.get(props.observingMode.get)
          val resolvedReadModeGain: (GmosAmpReadMode, GmosAmpGain) =
            resolvedReadModeGainGetter(props.observingMode.get)

          val filtersView: View[NonEmptyList[ImagingFilter]] = filters(props.observingMode)

          // Engineering filters are only offered to staff.
          val hiddenFilterTypes: Set[FilterType] =
            Set(FilterType.Spectroscopic) ++ Option.unless(props.isStaff)(FilterType.Engineering)

          val allowedFilters: Set[Filter] =
            Enumerated[Filter].all
              .filterNot(f => hiddenFilterTypes.contains(filterTypeGetter(f)))
              .toSet

          val initialFilters: NonEmptyList[ImagingFilter] =
            initialFiltersLens.get(props.observingMode.get)

          val variantView: View[ImagingVariant] = variant(props.observingMode)

          React.Fragment(
            MosPreImagingCheckbox(variantView, props.readonly),
            <.div(ExploreStyles.ImagingUpperGrid)(
              <.div(LucumaPrimeStyles.FormColumnCompact)(
                ImagingVariantEditor(
                  variantView,
                  filtersView.get.map(filtersEtmLens.get),
                  props.readonly,
                  preImagingCheckbox = true
                )
              ),
              <.div(LucumaPrimeStyles.FormColumnCompact)(
                CustomizableEnumSelectOptional(
                  id = "explicitBin".refined,
                  view = explicitBinning(props.observingMode).withDefault(defaultBinning),
                  defaultValue = defaultBinning.some,
                  label = "Binning".some,
                  helpId = Some("configuration/gmos/binning.md".refined),
                  disabled = disableAdvancedEdit,
                  dropdownMods = ^.aria.label := "Binning",
                  showCustomization = showCustomization,
                  allowRevertCustomization = allowRevertCustomization
                ),
                CustomizableEnumSelectOptional(
                  id = "explicitReadMode".refined,
                  view = explicitReadModeGain(props.observingMode)
                    .withDefault(defaultReadModeGain, resolvedReadModeGain),
                  defaultValue = defaultReadModeGain.some,
                  label = "Read Mode".some,
                  helpId = Some("configuration/gmos/read-mode.md".refined),
                  disabled = disableAdvancedEdit,
                  showCustomization = showCustomization,
                  allowRevertCustomization = allowRevertCustomization
                ),
                CustomizableEnumSelectOptional(
                  id = "explicitRoi".refined,
                  view = explicitRoi(props.observingMode).withDefault(defaultRoi),
                  defaultValue = defaultRoi.some,
                  label = "ROI".some,
                  helpId = Some("configuration/gmos/roi.md".refined),
                  disabled = disableAdvancedEdit,
                  showCustomization = showCustomization,
                  allowRevertCustomization = allowRevertCustomization
                )
              )
            ),
            <.div(ExploreStyles.ImagingLowerGrid)(
              ImagingFiltersPanel(
                instrument = props.instrument,
                exposureRules = (_: ImagingFilter) => ExposureTimeRules(props.instrument),
                filtersView = filtersView,
                filterLens = filtersFilterLens,
                etmLens = filtersEtmLens,
                coaddsLens = none,
                readModeColumn = none,
                initialFilters = initialFilters,
                allowedFilters = allowedFilters,
                makeImagingFilter = makeImagingFilter,
                requirementsExposureTimeMode = props.requirementsExposureTimeMode,
                units = props.units,
                calibrationRole = props.calibrationRole,
                allowRevertCustomization = allowRevertCustomization,
                readonly = disableSimpleEdit,
                showCustomization = showCustomization
              ),
              AdvancedConfigButtons(
                editState = editState,
                isCustomized = isCustomized(props.observingMode),
                revertConfig = props.revertConfig,
                revertCustomizations = revertCustomizations(props.observingMode),
                sequenceChanged = props.sequenceChanged,
                readonly = props.readonly
              )
            )
          )
  }

  // Gmos North Imaging
  case class GmosNorthImaging(
    programId:                    Program.Id,
    obsId:                        Observation.Id,
    calibrationRole:              Option[CalibrationRole],
    observingMode:                Aligner[ObservingMode.GmosNorthImaging, GmosNorthImagingInput],
    requirementsExposureTimeMode: Option[ExposureTimeMode],
    revertConfig:                 Option[IO[Unit]],
    sequenceChanged:              Callback,
    readonly:                     Boolean,
    units:                        WavelengthUnits,
    isStaff:                      Boolean
  ) extends ReactFnProps[GmosImagingConfigPanel.GmosNorthImaging](
        GmosImagingConfigPanel.GmosNorthImaging.component
      )
      with GmosImagingConfigPanel[
        ObservingMode.GmosNorthImaging,
        GmosNorthImagingInput
      ]

  object GmosNorthImaging
      extends GmosImagingConfigPanelBuilder[
        ObservingMode.GmosNorthImaging,
        GmosNorthImagingInput,
        GmosImagingConfigPanel.GmosNorthImaging,
        ObservingMode.GmosNorthImaging.ImagingFilter,
        GmosNorthFilter
      ] {

    inline override protected def revertCustomizations(
      aligner: AA
    )(using MonadError[IO, Throwable], Effect.Dispatch[IO], Logger[IO]): Callback =
      aligner.view(_.toInput).mod(_.revertCustomizations)

    inline override protected def variant(aligner: AA)(using
      MonadError[IO, Throwable],
      Effect.Dispatch[IO],
      Logger[IO]
    ): View[ImagingVariant] = aligner
      .zoom(
        ObservingMode.GmosNorthImaging.variant,
        GmosNorthImagingInput.variant.modify
      )
      .view(_.toInput.assign)

    inline override protected def filters(aligner: AA)(using
      MonadError[IO, Throwable],
      Effect.Dispatch[IO],
      Logger[IO]
    ): View[NonEmptyList[ObservingMode.GmosNorthImaging.ImagingFilter]] = aligner
      .zoom(
        ObservingMode.GmosNorthImaging.filters,
        GmosNorthImagingInput.filters.modify
      )
      .view(_.toList.map(_.toInput).assign)

    inline override protected def explicitBinning(aligner: AA)(using
      MonadError[IO, Throwable],
      Effect.Dispatch[IO],
      Logger[IO]
    ): View[Option[GmosBinning]] = aligner
      .zoom(
        ObservingMode.GmosNorthImaging.explicitBin,
        GmosNorthImagingInput.explicitBin.modify
      )
      .view(_.orUnassign)

    private val explicitReadMode =
      ObservingMode.GmosNorthImaging.explicitAmpReadMode

    private val explicitGain =
      ObservingMode.GmosNorthImaging.explicitAmpGain

    private def readGainAligner(
      aligner: AA
    ): Aligner[Option[(GmosAmpReadMode, GmosAmpGain)], GmosNorthImagingInput] =
      aligner
        .zoom(unsafeDisjointOptionZip(explicitReadMode, explicitGain), f => i => f(i))

    inline override protected def explicitReadModeGain(aligner: AA)(using
      MonadError[IO, Throwable],
      Effect.Dispatch[IO],
      Logger[IO]
    ): View[Option[(GmosAmpReadMode, GmosAmpGain)]] =
      readGainAligner(aligner)
        .viewMod { org =>
          val rg = org.unzip
          GmosNorthImagingInput.explicitAmpReadMode
            .replace(rg._1.orUnassign)
            .andThen(GmosNorthImagingInput.explicitAmpGain.replace(rg._2.orUnassign))
        }

    inline override protected def explicitRoi(aligner: AA)(using
      MonadError[IO, Throwable],
      Effect.Dispatch[IO],
      Logger[IO]
    ): View[Option[GmosRoi]] = aligner
      .zoom(
        ObservingMode.GmosNorthImaging.explicitRoi,
        GmosNorthImagingInput.explicitRoi.modify
      )
      .view(_.orUnassign)

    override protected val filtersLens                           = ObservingMode.GmosNorthImaging.filters
    override protected val filtersFilterLens                     = ObservingMode.GmosNorthImaging.ImagingFilter.filter
    override protected val filtersEtmLens                        =
      ObservingMode.GmosNorthImaging.ImagingFilter.exposureTimeMode
    override protected val initialFiltersLens                    =
      ObservingMode.GmosNorthImaging.initialFilters
    override val filterTypeGetter: GmosNorthFilter => FilterType = _.filterType
    protected val defaultBinningLens                             = ObservingMode.GmosNorthImaging.defaultBin
    protected val defaultReadModeGainLens                        =
      (ObservingMode.GmosNorthImaging.defaultAmpReadMode,
       ObservingMode.GmosNorthImaging.defaultAmpGain
      ).disjointZip
    protected val defaultRoiLens                                 = ObservingMode.GmosNorthImaging.defaultRoi

    inline override protected def resolvedReadModeGainGetter = mode =>
      val readMode = ObservingMode.GmosNorthImaging.explicitAmpReadMode
        .get(mode)
        .getOrElse(ObservingMode.GmosNorthImaging.defaultAmpReadMode.get(mode))
      val ampGain  = ObservingMode.GmosNorthImaging.explicitAmpGain
        .get(mode)
        .getOrElse(ObservingMode.GmosNorthImaging.defaultAmpGain.get(mode))
      (readMode, ampGain)

    inline override protected def makeImagingFilter(
      filter: GmosNorthFilter,
      etm:    ExposureTimeMode
    ) = ObservingMode.GmosNorthImaging.ImagingFilter(filter, etm)
  }

  // Gmos South Imaging
  case class GmosSouthImaging(
    programId:                    Program.Id,
    obsId:                        Observation.Id,
    calibrationRole:              Option[CalibrationRole],
    observingMode:                Aligner[ObservingMode.GmosSouthImaging, GmosSouthImagingInput],
    requirementsExposureTimeMode: Option[ExposureTimeMode],
    revertConfig:                 Option[IO[Unit]],
    sequenceChanged:              Callback,
    readonly:                     Boolean,
    units:                        WavelengthUnits,
    isStaff:                      Boolean
  ) extends ReactFnProps[GmosImagingConfigPanel.GmosSouthImaging](
        GmosImagingConfigPanel.GmosSouthImaging.component
      )
      with GmosImagingConfigPanel[
        ObservingMode.GmosSouthImaging,
        GmosSouthImagingInput
      ]

  object GmosSouthImaging
      extends GmosImagingConfigPanelBuilder[
        ObservingMode.GmosSouthImaging,
        GmosSouthImagingInput,
        GmosImagingConfigPanel.GmosSouthImaging,
        ObservingMode.GmosSouthImaging.ImagingFilter,
        GmosSouthFilter
      ] {

    inline override protected def revertCustomizations(
      aligner: AA
    )(using MonadError[IO, Throwable], Effect.Dispatch[IO], Logger[IO]): Callback =
      aligner.view(_.toInput).mod(_.revertCustomizations)

    inline override protected def variant(aligner: AA)(using
      MonadError[IO, Throwable],
      Effect.Dispatch[IO],
      Logger[IO]
    ): View[ImagingVariant] = aligner
      .zoom(
        ObservingMode.GmosSouthImaging.variant,
        GmosSouthImagingInput.variant.modify
      )
      .view(_.toInput.assign)

    inline override protected def filters(aligner: AA)(using
      MonadError[IO, Throwable],
      Effect.Dispatch[IO],
      Logger[IO]
    ): View[NonEmptyList[ObservingMode.GmosSouthImaging.ImagingFilter]] =
      aligner
        .zoom(
          ObservingMode.GmosSouthImaging.filters,
          GmosSouthImagingInput.filters.modify
        )
        .view(_.toList.map(_.toInput).assign)

    inline override protected def explicitBinning(aligner: AA)(using
      MonadError[IO, Throwable],
      Effect.Dispatch[IO],
      Logger[IO]
    ): View[Option[GmosBinning]] = aligner
      .zoom(
        ObservingMode.GmosSouthImaging.explicitBin,
        GmosSouthImagingInput.explicitBin.modify
      )
      .view(_.orUnassign)

    private val explicitReadMode =
      ObservingMode.GmosSouthImaging.explicitAmpReadMode

    private val explicitGain =
      ObservingMode.GmosSouthImaging.explicitAmpGain

    private def readGainAligner(
      aligner: AA
    ): Aligner[Option[(GmosAmpReadMode, GmosAmpGain)], GmosSouthImagingInput] =
      aligner
        .zoom(unsafeDisjointOptionZip(explicitReadMode, explicitGain), f => i => f(i))

    inline override protected def explicitReadModeGain(aligner: AA)(using
      MonadError[IO, Throwable],
      Effect.Dispatch[IO],
      Logger[IO]
    ): View[Option[(GmosAmpReadMode, GmosAmpGain)]] =
      readGainAligner(aligner)
        .viewMod { org =>
          val rg = org.unzip
          GmosSouthImagingInput.explicitAmpReadMode
            .replace(rg._1.orUnassign)
            .andThen(GmosSouthImagingInput.explicitAmpGain.replace(rg._2.orUnassign))
        }

    inline override protected def explicitRoi(aligner: AA)(using
      MonadError[IO, Throwable],
      Effect.Dispatch[IO],
      Logger[IO]
    ): View[Option[GmosRoi]] = aligner
      .zoom(
        ObservingMode.GmosSouthImaging.explicitRoi,
        GmosSouthImagingInput.explicitRoi.modify
      )
      .view(_.orUnassign)

    override protected val filtersLens        = ObservingMode.GmosSouthImaging.filters
    override protected val filtersFilterLens  = ObservingMode.GmosSouthImaging.ImagingFilter.filter
    override protected val filtersEtmLens     =
      ObservingMode.GmosSouthImaging.ImagingFilter.exposureTimeMode
    override protected val initialFiltersLens =
      ObservingMode.GmosSouthImaging.initialFilters
    override protected val filterTypeGetter   = _.filterType
    protected val defaultBinningLens          = ObservingMode.GmosSouthImaging.defaultBin
    protected val defaultReadModeGainLens     =
      (ObservingMode.GmosSouthImaging.defaultAmpReadMode,
       ObservingMode.GmosSouthImaging.defaultAmpGain
      ).disjointZip
    protected val defaultRoiLens              = ObservingMode.GmosSouthImaging.defaultRoi

    inline override protected def resolvedReadModeGainGetter = mode =>
      val readMode = ObservingMode.GmosSouthImaging.explicitAmpReadMode
        .get(mode)
        .getOrElse(ObservingMode.GmosSouthImaging.defaultAmpReadMode.get(mode))
      val ampGain  = ObservingMode.GmosSouthImaging.explicitAmpGain
        .get(mode)
        .getOrElse(ObservingMode.GmosSouthImaging.defaultAmpGain.get(mode))
      (readMode, ampGain)

    inline override protected def makeImagingFilter(
      filter: GmosSouthFilter,
      etm:    ExposureTimeMode
    ) = ObservingMode.GmosSouthImaging.ImagingFilter(filter, etm)
  }
}
