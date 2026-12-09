// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package observe.ui.components.sequence.byInstrument

import cats.effect.IO
import crystal.react.View
import eu.timepit.refined.types.string.NonEmptyString
import japgolly.scalajs.react.*
import japgolly.scalajs.react.vdom.VdomNode
import lucuma.core.enums.Instrument
import lucuma.core.enums.SequenceType
import lucuma.core.model.Attachment
import lucuma.core.model.Observation
import lucuma.core.model.sequence.Atom
import lucuma.core.model.sequence.ExecutionConfig
import lucuma.core.model.sequence.Step
import lucuma.core.model.sequence.gmos
import lucuma.core.model.sequence.gmos.GmosNodAndShuffle
import lucuma.react.common.*
import lucuma.schemas.model.ExecutionVisits
import lucuma.schemas.model.ItcResultValues
import lucuma.ui.sequence.IsEditEnabled
import lucuma.ui.sequence.IsEditing
import lucuma.ui.sequence.SelectedRowId
import lucuma.ui.sequence.SequenceColumnProfile
import lucuma.ui.sequence.byInstrument.SpectroscopySequenceTable
import observe.model.ExecutionState
import observe.model.StepProgress
import observe.model.odb.RecordedVisit
import observe.ui.components.sequence.SequenceTable
import observe.ui.components.sequence.SequenceTableBuilder
import observe.ui.model.ObservationRequests
import observe.ui.model.enums.ClientMode

final case class GmosSouthSpectroscopySequenceTable(
  clientMode:           ClientMode,
  obsId:                Observation.Id,
  config:               View[ExecutionConfig.GmosSouth],
  acquisitionItc:       Option[ItcResultValues],
  scienceItc:           ItcResultValues,
  visits:               View[Option[ExecutionVisits]],
  executionState:       ExecutionState,
  currentRecordedVisit: Option[RecordedVisit],
  progress:             Option[StepProgress],
  selectedRowId:        Option[SelectedRowId],
  setSelectedRowId:     SelectedRowId => Callback,
  requests:             ObservationRequests,
  isPreview:            Boolean,
  columnProfile:        SequenceColumnProfile,
  onBreakpointFlip:     (Observation.Id, Step.Id) => Callback,
  getMaskName:          Attachment.Id => Option[NonEmptyString],
  sequenceControls:     VdomNode,
  isEditEnabled:        IsEditEnabled,
  isEditingAcquisition: View[IsEditing],
  isEditingScience:     View[IsEditing],
  remoteReplace:        SequenceType => List[Atom[gmos.DynamicConfig.GmosSouth]] => IO[
    List[Atom[gmos.DynamicConfig.GmosSouth]]
  ]
) extends ReactFnProps(GmosSouthSpectroscopySequenceTable.component)
    with SequenceTable[gmos.StaticConfig.GmosSouth, gmos.DynamicConfig.GmosSouth](
      Instrument.GmosSouth
    )
    with SpectroscopySequenceTable[gmos.DynamicConfig.GmosSouth]:
  lazy val toInstrumentVisits =
    case ExecutionVisits.GmosSouth(visits) => visits

  override def maskName(attachmentId: Attachment.Id): Option[NonEmptyString] =
    getMaskName(attachmentId)

  override def gmosNodAndShuffle: Option[GmosNodAndShuffle] = config.get.static.nodAndShuffle

object GmosSouthSpectroscopySequenceTable
    extends SequenceTableBuilder[gmos.StaticConfig.GmosSouth, gmos.DynamicConfig.GmosSouth](
      Instrument.GmosSouth
    )
