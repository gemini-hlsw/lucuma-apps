// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.config

import cats.data.NonEmptyList
import cats.syntax.all.*
import crystal.react.View
import explore.common.Aligner
import japgolly.scalajs.react.vdom.html_<^.*
import lucuma.core.enums.GmosNodAndShufflePreset
import lucuma.core.model.ExposureTimeMode
import lucuma.core.util.TimeSpan
import lucuma.schemas.ObservationDB.Types.GmosNodAndShuffleConfigInput
import lucuma.schemas.model.GmosNodAndShuffleOption

/** Props shared by the GMOS panels of the modes that have the nod & shuffle option. */
trait GmosNodAndShufflePanelProps[Grating, Filter, Fpu]
    extends GmosSpectroscopyPanelProps[Grating, Filter, Fpu]:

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

  /** The presets the mode offers. The first is the one its defaults come from. */
  def nodAndShufflePresets: NonEmptyList[GmosNodAndShufflePreset]

  override def nodAndShuffleSection(disabled: Boolean): Option[VdomNode] =
    nodAndShuffle.map: aligner =>
      GmosNodAndShuffleFields(
        nodAndShuffle = aligner,
        linkedTimes = nodAndShuffleLinkedTimes,
        adjustedFrom = nodAndShuffleAdjustedFrom,
        presets = nodAndShufflePresets,
        disabled = disabled,
        showCustomization = showCustomization,
        allowRevertCustomization = allowRevertCustomization
      )
