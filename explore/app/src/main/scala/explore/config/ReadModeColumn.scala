// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.config

import crystal.react.View
import eu.timepit.refined.types.string.NonEmptyString
import explore.components.HelpIcon
import explore.components.ui.ExploreStyles
import explore.model.Help
import explore.syntax.ui.*
import japgolly.scalajs.react.vdom.html_<^.*
import lucuma.core.model.ExposureTimeMode
import lucuma.core.util.Display
import lucuma.core.util.Enumerated
import lucuma.react.common.Css
import lucuma.ui.primereact.*
import lucuma.ui.primereact.given
import monocle.Lens

/**
 * The read mode column of a configuration grid (an imaging filter or a GNIRS central wavelength): a
 * read mode chosen for each row, or Auto. As in the ODB, a read mode applies to a time-and-count
 * row only. A signal-to-noise row shows Auto and cannot change it, and switching a row to
 * signal-to-noise clears its read mode.
 */
final case class ReadModeColumn[Row](
  helpId:   Help.Id,
  dropdown: (View[Row], NonEmptyString, Boolean) => VdomNode,
  clear:    Row => Row
):
  def header(clazz: TagMod): VdomNode =
    <.span(clazz)("Read Mode", HelpIcon(helpId))

  /**
   * The grid cell for `row`. It is locked to Auto when `readonly`, for a signal-to-noise row, and
   * when `autoOnly` gives a reason. The tooltip, which explains why it is locked to Auto, is on the
   * cell because a disabled control gets no pointer events.
   */
  def cell(
    clazz:    Css,
    row:      View[Row],
    etm:      ExposureTimeMode,
    id:       NonEmptyString,
    readonly: Boolean,
    autoOnly: Option[String] = None
  ): VdomNode =
    val reason: Option[String] =
      autoOnly.orElse(
        Option.unless(ReadModeColumn.isTimeAndCount(etm))(ReadModeColumn.SignalToNoiseReason)
      )
    <.span(clazz)(dropdown(row, id, readonly || reason.isDefined))
      .withOptionalTooltip(reason.map(r => r: VdomNode))

  /**
   * `lens` with the row's read mode cleared whenever the exposure time mode becomes
   * signal-to-noise.
   */
  def etmLens(lens: Lens[Row, ExposureTimeMode]): Lens[Row, ExposureTimeMode] =
    Lens[Row, ExposureTimeMode](lens.get): etm =>
      row =>
        val updated = lens.replace(etm)(row)
        if ReadModeColumn.isTimeAndCount(etm) then updated else clear(updated)

object ReadModeColumn:
  val SignalToNoiseReason: String =
    "In Signal / Noise mode the read mode is selected automatically. Use Time & Count to choose it."

  def isTimeAndCount(etm: ExposureTimeMode): Boolean =
    ExposureTimeMode.timeAndCount.getOption(etm).isDefined

  /**
   * A column editing `readMode`, which is absent for Auto. `alsoClear` clears what was set for the
   * explicit read mode, e.g. the Flamingos 2 reads, whenever the read mode changes or is cleared.
   */
  def dropdown[Row, A](
    helpId:    Help.Id,
    readMode:  Lens[Row, Option[A]],
    alsoClear: Row => Row = (r: Row) => r
  )(using Enumerated[Option[A]], Display[Option[A]]): ReadModeColumn[Row] =
    val chosen: Lens[Row, Option[A]] =
      Lens[Row, Option[A]](readMode.get): rm =>
        row =>
          if Enumerated[Option[A]].eqv(readMode.get(row), rm) then row
          else alsoClear(readMode.replace(rm)(row))

    ReadModeColumn[Row](
      helpId = helpId,
      dropdown = (row, id, disabled) =>
        FormEnumDropdownView(
          id = id,
          value = row.zoom(chosen),
          label = "Read Mode",
          labelClass = ExploreStyles.HiddenLabel,
          disabled = disabled
        ),
      clear = readMode.replace(None).andThen(alsoClear)
    )
