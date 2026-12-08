// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package observe.ui.components.sequence.byInstrument

import cats.data.NonEmptyList
import cats.effect.IO
import crystal.react.View
import eu.timepit.refined.types.string.NonEmptyString
import japgolly.scalajs.react.*
import japgolly.scalajs.react.vdom.VdomNode
import lucuma.core.enums.Instrument
import lucuma.core.enums.SequenceType
import lucuma.core.model.Observation
import lucuma.core.model.sequence.Atom
import lucuma.core.model.sequence.ExecutionConfig
import lucuma.core.model.sequence.Step
import lucuma.core.model.sequence.scorpio.ScorpioDynamicConfig
import lucuma.core.model.sequence.scorpio.ScorpioStaticConfig
import lucuma.react.common.*
import lucuma.schemas.model.ExecutionVisits
import lucuma.schemas.model.PeakPixel
import lucuma.schemas.model.Visit
import lucuma.ui.sequence.IsEditEnabled
import lucuma.ui.sequence.IsEditing
import lucuma.ui.sequence.SelectedRowId
import lucuma.ui.sequence.SequenceColumnProfile
import lucuma.ui.sequence.SignalToNoiseValue
import observe.model.ExecutionState
import observe.model.StepProgress
import observe.model.odb.RecordedVisit
import observe.ui.components.sequence.SequenceTable
import observe.ui.components.sequence.SequenceTableBuilder
import observe.ui.model.ObservationRequests
import observe.ui.model.enums.ClientMode

case class ScorpioSequenceTable(
  clientMode:           ClientMode,
  obsId:                Observation.Id,
  config:               View[ExecutionConfig[ScorpioStaticConfig, ScorpioDynamicConfig]],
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
  sequenceControls:     VdomNode,
  isEditingAcquisition: View[IsEditing],
  isEditingScience:     View[IsEditing]
) extends ReactFnProps(ScorpioSequenceTable.component)
    with SequenceTable[ScorpioStaticConfig, ScorpioDynamicConfig](Instrument.Scorpio):
  // Sequence editing is not supported for Scorpio yet.
  val isEditEnabled: IsEditEnabled = IsEditEnabled(false)

  val remoteReplace: SequenceType => List[Atom[ScorpioDynamicConfig]] => IO[
    List[Atom[ScorpioDynamicConfig]]
  ] = _ => IO.pure

  // The ODB has no ITC for Scorpio yet.
  val signalToNoise
    : SequenceType => Option[NonEmptyString] => ScorpioDynamicConfig => Option[SignalToNoiseValue] =
    _ => _ => _ => None

  val peakPixel
    : SequenceType => Option[NonEmptyString] => ScorpioDynamicConfig => Option[PeakPixel] =
    _ => _ => _ => None

  // ExecutionVisits has no Scorpio case yet.
  lazy val toInstrumentVisits
    : PartialFunction[ExecutionVisits, NonEmptyList[Visit[ScorpioDynamicConfig]]] =
    PartialFunction.empty

object ScorpioSequenceTable
    extends SequenceTableBuilder[ScorpioStaticConfig, ScorpioDynamicConfig](Instrument.Scorpio)
