// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.config

import crystal.react.View
import eu.timepit.refined.types.string.NonEmptyString
import explore.components.HelpIcon
import explore.components.ui.ExploreStyles
import explore.model.Help
import japgolly.scalajs.react.vdom.html_<^.*
import lucuma.core.model.ExposureTimeMode
import lucuma.core.util.Display
import lucuma.core.util.Enumerated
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
  helpId: Help.Id,
  editor: (View[Row], ExposureTimeMode, NonEmptyString, Boolean) => VdomNode,
  clear:  Row => Row
):
  def header(clazz: TagMod): VdomNode =
    <.span(clazz)("Read Mode", HelpIcon(helpId))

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
  def isTimeAndCount(etm: ExposureTimeMode): Boolean =
    ExposureTimeMode.timeAndCount.getOption(etm).isDefined

  /**
   * A column editing `readMode`, which is absent for Auto. `alsoClear` clears whatever else applies
   * only with an explicit read mode, e.g. the Flamingos 2 reads.
   */
  def dropdown[Row, A](
    helpId:    Help.Id,
    readMode:  Lens[Row, Option[A]],
    alsoClear: Row => Row = (r: Row) => r
  )(using Enumerated[Option[A]], Display[Option[A]]): ReadModeColumn[Row] =
    ReadModeColumn[Row](
      helpId = helpId,
      editor = (row, etm, id, readonly) =>
        FormEnumDropdownView(
          id = id,
          value = row.zoom(readMode),
          label = "Read Mode",
          labelClass = ExploreStyles.HiddenLabel,
          disabled = readonly || !isTimeAndCount(etm)
        ),
      clear = readMode.replace(None).andThen(alsoClear)
    )
