// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.config.sequence.byInstrument

import cats.effect.IO
import cats.syntax.all.*
import crystal.react.View
import explore.config.sequence.SequenceTable
import explore.config.sequence.SequenceTableBuilder
import explore.model.enums.WavelengthUnits
import lucuma.core.enums.GnirsFilter
import lucuma.core.enums.Instrument
import lucuma.core.enums.SequenceType
import lucuma.core.model.sequence.*
import lucuma.core.model.sequence.gnirs.GnirsDynamicConfig
import lucuma.core.model.sequence.gnirs.GnirsStaticConfig
import lucuma.react.common.ReactFnProps
import lucuma.react.table.ColumnId
import lucuma.schemas.model.ExecutionVisits
import lucuma.schemas.model.GnirsAcquisitionItcResult
import lucuma.schemas.model.ItcResultValues
import lucuma.ui.sequence.IsEditEnabled
import lucuma.ui.sequence.IsEditing
import lucuma.ui.sequence.SequenceColumnProfile
import lucuma.ui.sequence.SequenceColumns
import lucuma.ui.sequence.byInstrument.GnirsImagingItcSequenceTable

final case class GnirsImagingSequenceTable(
  visits:               View[Option[ExecutionVisits]],
  staticConfig:         GnirsStaticConfig,
  acquisition:          View[List[Atom[GnirsDynamicConfig]]],
  science:              View[List[Atom[GnirsDynamicConfig]]],
  acquisitionItc:       Option[GnirsAcquisitionItcResult],
  itcPerFilter:         Map[GnirsFilter, ItcResultValues],
  isEditEnabled:        IsEditEnabled,
  isEditingAcquisition: View[IsEditing],
  isEditingScience:     View[IsEditing],
  isUserStaffOrAdmin:   Boolean,
  wavelengthUnits:      WavelengthUnits,
  remoteReplace:        SequenceType => List[Atom[GnirsDynamicConfig]] => IO[
    List[Atom[GnirsDynamicConfig]]
  ],
  columnProfile:        SequenceColumnProfile
) extends ReactFnProps(GnirsImagingSequenceTable.component)
    with SequenceTable[GnirsStaticConfig, GnirsDynamicConfig]
    with GnirsImagingItcSequenceTable:
  val toInstrumentVisits =
    case ExecutionVisits.Gnirs(visits) => visits

  override def gnirsWellDepth = Some(staticConfig.wellDepth)

  val filterFromDynamicConfig: GnirsDynamicConfig => Option[GnirsFilter] =
    _.filter.some

object GnirsImagingSequenceTable
    extends SequenceTableBuilder[GnirsStaticConfig, GnirsDynamicConfig](Instrument.Gnirs):
  override protected val hiddenColumnIds: Set[ColumnId] =
    Set(SequenceColumns.GratingColumnId, SequenceColumns.FPUColumnId)
