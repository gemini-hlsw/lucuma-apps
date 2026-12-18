// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.config

import cats.syntax.all.*
import crystal.react.View
import explore.common.Aligner
import explore.components.*
import explore.components.ui.ExploreStyles
import explore.model.ExposureTimeRules
import explore.model.Help
import japgolly.scalajs.react.vdom.html_<^.*
import lucuma.core.enums.*
import lucuma.core.model.ExposureTimeMode
import lucuma.core.util.Display
import lucuma.core.util.Enumerated
import lucuma.core.util.TimeSpan
import lucuma.refined.*
import lucuma.schemas.ObservationDB.Types.GmosNodAndShuffleConfigInput
import lucuma.schemas.model.GmosNodAndShuffleOption
import lucuma.ui.primereact.*
import lucuma.ui.syntax.all.given

/**
 * The long slit Acquisition panel contents, shared by GN and GS.
 */
/**
 * The GMOS acquisition form: an ROI, a filter and an exposure time mode. Shared by long slit and
 * IFU, which offer different ROI pairs, hence the type parameter.
 */
private[config] def gmosAcqPanel[Roi: Enumerated: Display, Filter: Enumerated: Display](
  props:            GmosSpectroscopyPanelProps[?, ?, ?],
  disabled:         Boolean,
  roiView:          View[Option[Roi]],
  defaultRoi:       Roi,
  filterView:       View[Option[Filter]],
  defaultFilter:    Filter,
  excludedFilters:  Set[Filter],
  exposureTimeMode: View[ExposureTimeMode]
): VdomNode =
  <.div(
    ExploreStyles.AcquisitionCustomizationGrid,
    <.div(
      LucumaPrimeStyles.FormColumnCompact,
      CustomizableEnumSelectOptional(
        id = "acq-explicit-roi".refined,
        view = roiView,
        defaultValue = defaultRoi.some,
        label = "ROI".some,
        helpId = None,
        disabled = disabled,
        showCustomization = props.showCustomization,
        allowRevertCustomization =
          props.allowRevertCustomization || props.permissions.isOnlyForOngoing
      ),
      CustomizableEnumSelectOptional(
        id = "acq-explicit-filter".refined,
        view = filterView,
        defaultValue = defaultFilter.some,
        exclude = excludedFilters,
        label = "Filter".some,
        helpId = None,
        disabled = disabled,
        showCustomization = props.showCustomization,
        allowRevertCustomization =
          props.allowRevertCustomization || props.permissions.isOnlyForOngoing
      )
    ),
    <.div(
      LucumaPrimeStyles.FormColumnCompact,
      ExposureTimeModeEditor(
        instrument = props.instrument,
        exposureRules = ExposureTimeRules(props.instrument),
        wavelength = none,
        exposureTimeMode = exposureTimeMode,
        coadds = none,
        scienceMode = ScienceMode.Imaging,
        readonly = props.permissions.isReadonly,
        units = props.units,
        calibrationRole = props.calibrationRole,
        idPrefix = "gmosAcq".refined,
        forceCount = Some(1.refined)
      )
    )
  )

/** Props shared by the two GMOS long slit panels. Long slit has no MOS mask. */
trait GmosLongSlitPanelProps[Grating, Filter, Fpu]
    extends GmosSpectroscopyPanelProps[Grating, Filter, Fpu]:
  override def maskControl: VdomNode = EmptyVdom

  /** The nod & shuffle option, when it is on. The mode comes with or without it. */
  def nodAndShuffle: Option[Aligner[GmosNodAndShuffleOption, GmosNodAndShuffleConfigInput]]

  /**
   * The exposure time mode together with the nod & shuffle option. A time and count mode sets the
   * time of a whole step, which is 2 x time per position x cycles, so an edit of one of the three
   * changes another and both are sent at once.
   */
  def exposureAndNodAndShuffle: View[(ExposureTimeMode, Option[GmosNodAndShuffleOption])]

  def exposureTimeModeView: View[ExposureTimeMode] =
    exposureAndNodAndShuffle.zoom(_._1): edit =>
      (exposureTimeMode, option) =>
        val next: ExposureTimeMode = edit(exposureTimeMode)
        (next, option.map(_.withExposureTimeMode(exposureTimeMode, next)))

  /**
   * The time and count exposure time, where the step does not last that. Nod & shuffle rounds the
   * time per position, so a step is not always as long as asked.
   */
  def nodAndShuffleAdjustedFrom: Option[TimeSpan] =
    val (current: ExposureTimeMode, option: Option[GmosNodAndShuffleOption]) =
      exposureAndNodAndShuffle.get
    (GmosNodAndShuffleOption.StepTime.getOption(current), option.map(_.stepTime))
      .mapN((asked, step) => Option.when(asked =!= step)(asked))
      .flatten

  /** The nod & shuffle option, where its times are linked to the time of a step. */
  def nodAndShuffleLinkedTimes: Option[View[GmosNodAndShuffleOption]] =
    val (current: ExposureTimeMode, option: Option[GmosNodAndShuffleOption]) =
      exposureAndNodAndShuffle.get
    option
      .filter(_ => GmosNodAndShuffleOption.StepTime.getOption(current).isDefined)
      .map: nodAndShuffle =>
        exposureAndNodAndShuffle.zoom(_._2.getOrElse(nodAndShuffle)): edit =>
          (exposureTimeMode, option) =>
            val next: GmosNodAndShuffleOption = edit(option.getOrElse(nodAndShuffle))
            (GmosNodAndShuffleOption.StepTime.replace(next.stepTime)(exposureTimeMode), next.some)

  /** Nod & shuffle has slits of its own. */
  def slitFpuType: GmosFpuType =
    if nodAndShuffle.isDefined then GmosFpuType.NodAndShuffle else GmosFpuType.LongSlit

  override def nodAndShuffleSection(disabled: Boolean): Option[VdomNode] =
    nodAndShuffle.map: aligner =>
      GmosNodAndShuffleFields(
        nodAndShuffle = aligner,
        linkedTimes = nodAndShuffleLinkedTimes,
        adjustedFrom = nodAndShuffleAdjustedFrom,
        presets = GmosNodAndShufflePreset.ForLongSlit,
        disabled = disabled,
        showCustomization = showCustomization,
        allowRevertCustomization = allowRevertCustomization
      )

  override def fpuLabel: String           = "FPU"
  override def fpuHelpId: Option[Help.Id] = Some("configuration/gmos/fpu.md".refined)
