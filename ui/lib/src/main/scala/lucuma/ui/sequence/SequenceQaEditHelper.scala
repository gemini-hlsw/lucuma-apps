// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.ui.sequence

import cats.Applicative
import cats.data.NonEmptyList
import cats.effect.IO
import cats.syntax.all.*
import clue.*
import clue.data.syntax.*
import crystal.react.*
import crystal.react.View
import crystal.react.ViewList
import eu.timepit.refined.types.string.NonEmptyString
import japgolly.scalajs.react.*
import japgolly.scalajs.react.vdom.html_<^.*
import lucuma.core.enums.DatasetQaState
import lucuma.react.primereact.Message
import lucuma.react.primereact.Tooltip
import lucuma.react.primereact.tooltip.*
import lucuma.schemas.ObservationDB
import lucuma.schemas.model.AtomRecord
import lucuma.schemas.model.Dataset
import lucuma.schemas.model.ExecutionVisits
import lucuma.schemas.model.StepRecord
import lucuma.schemas.model.Visit
import lucuma.schemas.odb.VisitQueriesGQL
import lucuma.ui.primereact.ToastCtx
import lucuma.ui.sequence.*
import lucuma.ui.syntax.render.*
import monocle.Traversal
import org.typelevel.log4cats.Logger

import scala.collection.immutable.HashSet

// Methods for dealing with dataset QA editing on the sequence table.
trait SequenceQaEditHelper:
  protected def renderQALabel(
    qaState: Option[DatasetQaState],
    comment: Option[NonEmptyString]
  ): String =
    qaState.fold("QA Not Set")(_.shortName) + comment.fold("")(c => s": $c")

  protected def renderQaIcon(
    qaState: Option[DatasetQaState],
    comment: Option[NonEmptyString]
  ): VdomNode =
    <.span(qaState.renderVdom)
      .withTooltip(content = renderQALabel(qaState, comment), position = Tooltip.Position.Top)

  private val gmosNorthDatasets: Traversal[ExecutionVisits, List[Dataset]] =
    ExecutionVisits.gmosNorth
      .andThen(ExecutionVisits.GmosNorth.visits)
      .each
      .andThen(Visit.GmosNorth.atoms)
      .each
      .andThen(AtomRecord.GmosNorth.steps)
      .each
      .andThen(StepRecord.GmosNorth.datasets)

  private val gmosSouthDatasets: Traversal[ExecutionVisits, List[Dataset]] =
    ExecutionVisits.gmosSouth
      .andThen(ExecutionVisits.GmosSouth.visits)
      .each
      .andThen(Visit.GmosSouth.atoms)
      .each
      .andThen(AtomRecord.GmosSouth.steps)
      .each
      .andThen(StepRecord.GmosSouth.datasets)

  private val flamingos2Datasets: Traversal[ExecutionVisits, List[Dataset]] =
    ExecutionVisits.flamingos2
      .andThen(ExecutionVisits.Flamingos2.visits)
      .each
      .andThen(Visit.Flamingos2.atoms)
      .each
      .andThen(AtomRecord.Flamingos2.steps)
      .each
      .andThen(StepRecord.Flamingos2.datasets)

  private val igrins2Datasets: Traversal[ExecutionVisits, List[Dataset]] =
    ExecutionVisits.igrins2
      .andThen(ExecutionVisits.Igrins2.visits)
      .each
      .andThen(Visit.Igrins2.atoms)
      .each
      .andThen(AtomRecord.Igrins2.steps)
      .each
      .andThen(StepRecord.Igrins2.datasets)

  private val ghostDatasets: Traversal[ExecutionVisits, List[Dataset]] =
    ExecutionVisits.ghost
      .andThen(ExecutionVisits.Ghost.visits)
      .each
      .andThen(Visit.Ghost.atoms)
      .each
      .andThen(AtomRecord.Ghost.steps)
      .each
      .andThen(StepRecord.Ghost.datasets)

  private val gnirsDatasets: Traversal[ExecutionVisits, List[Dataset]] =
    ExecutionVisits.gnirs
      .andThen(ExecutionVisits.Gnirs.visits)
      .each
      .andThen(Visit.Gnirs.atoms)
      .each
      .andThen(AtomRecord.Gnirs.steps)
      .each
      .andThen(StepRecord.Gnirs.datasets)

  private val scorpioDatasets: Traversal[ExecutionVisits, List[Dataset]] =
    ExecutionVisits.scorpio
      .andThen(ExecutionVisits.Scorpio.visits)
      .each
      .andThen(Visit.Scorpio.atoms)
      .each
      .andThen(AtomRecord.Scorpio.steps)
      .each
      .andThen(StepRecord.Scorpio.datasets)

  // Every dataset of the visits, whichever the instrument.
  private val allDatasets: Traversal[ExecutionVisits, Dataset] =
    new Traversal[ExecutionVisits, Dataset]:
      def modifyA[F[_]: Applicative](f: Dataset => F[Dataset])(
        visits: ExecutionVisits
      ): F[ExecutionVisits] =
        val datasets: Traversal[ExecutionVisits, List[Dataset]] = visits match
          case _: ExecutionVisits.GmosNorth  => gmosNorthDatasets
          case _: ExecutionVisits.GmosSouth  => gmosSouthDatasets
          case _: ExecutionVisits.Flamingos2 => flamingos2Datasets
          case _: ExecutionVisits.Igrins2    => igrins2Datasets
          case _: ExecutionVisits.Ghost      => ghostDatasets
          case _: ExecutionVisits.Gnirs      => gnirsDatasets
          case _: ExecutionVisits.Scorpio    => scorpioDatasets
        datasets.each.modifyA(f)(visits)

  private def datasetQaView(
    visits:    View[ExecutionVisits],
    datasetId: Dataset.Id
  ): ViewList[EditableQaFields] =
    visits.zoom:
      allDatasets.filter(_.id === datasetId).andThen(EditableQaFields.fromDataset)

  // Applies the QA fields the server reports for each dataset, in one pass over the visits.
  private def patchDatasets(updated: List[(Dataset.Id, EditableQaFields)])(
    visits: ExecutionVisits
  ): ExecutionVisits =
    val fieldsById: Map[Dataset.Id, EditableQaFields] = updated.toMap
    allDatasets.modify(dataset =>
      fieldsById.get(dataset.id).fold(dataset)(EditableQaFields.fromDataset.replace(_)(dataset))
    )(visits)

  // Returns the QA fields of the datasets the server actually updated, or None when there's no QA
  // state to set.
  private def updateDatasetsQa(
    mode:       QaBulkMode,
    datasetIds: NonEmptyList[Dataset.Id],
    qaFields:   EditableQaFields
  )(using
    FetchClient[IO, ObservationDB],
    Logger[IO]
  ): Option[IO[List[(Dataset.Id, EditableQaFields)]]] =
    val ids: List[Dataset.Id] = datasetIds.toList
    val update                = mode match
      case QaBulkMode.OnlyUnset =>
        qaFields.qaState.map: qaState =>
          VisitQueriesGQL
            .UpdateUnsetDatasetsQa[IO]
            .execute(ids, qaState, qaFields.comment.orIgnore)
            .raiseGraphQLErrors
            .map(_.updateDatasets.datasets.map(d => d.id -> EditableQaFields(d.qaState, d.comment)))
      case QaBulkMode.Overwrite =>
        qaFields.qaState.map: qaState =>
          VisitQueriesGQL
            .UpdateDatasetsQa[IO]
            .execute(ids, qaState, qaFields.comment.orIgnore)
            .raiseGraphQLErrors
            .map(_.updateDatasets.datasets.map(d => d.id -> EditableQaFields(d.qaState, d.comment)))
      case QaBulkMode.Clear     =>
        VisitQueriesGQL
          .ClearDatasetsQa[IO]
          .execute(ids)
          .raiseGraphQLErrors
          .map(_.updateDatasets.datasets.map(d => d.id -> EditableQaFields(d.qaState, d.comment)))
          .some
    update.map(_.onError:
      case e => Logger[IO].error(e)(s"Error updating dataset QA state for $datasetIds"))

  /**
   * Applies `mode` to `datasetIds` in one mutation: sets `qaFields`, skipping or overwriting
   * datasets that already have a QA state, or clears their QA state and comment.
   */
  protected def onDatasetsQaChange(
    visits:             View[Option[ExecutionVisits]],
    datasetIdsInFlight: View[HashSet[Dataset.Id]]
  )(using
    FetchClient[IO, ObservationDB],
    ToastCtx[IO],
    Logger[IO]
  ): QaBulkMode => NonEmptyList[Dataset.Id] => EditableQaFields => Callback =
    mode =>
      datasetIds =>
        qaFields =>
          (visits.toOptionView, updateDatasetsQa(mode, datasetIds, qaFields)).mapN {
            (visits, update) =>
              val ids: Set[Dataset.Id] = datasetIds.toList.toSet

              datasetIdsInFlight.mod(_ ++ ids) >>
                update
                  .flatMap: updated =>
                    (visits.mod(patchDatasets(updated)) >> datasetIdsInFlight.mod(_ -- ids)).to[IO]
                  .handleErrorWith: e =>
                    datasetIdsInFlight.async.mod(_ -- ids) >>
                      ToastCtx[IO].showToast(
                        s"Error updating the QA state of ${DatasetQaBulkEdit.datasetCount(ids.size)}: ${e.getMessage}",
                        Message.Severity.Error,
                        sticky = true
                      )
                  .runAsync
          }.orEmpty // Nothing to do without visits or without a state to set.

  private def updateDatasetQa(datasetId: Dataset.Id, qaFields: EditableQaFields)(using
    FetchClient[IO, ObservationDB],
    Logger[IO]
  ): IO[Unit] =
    VisitQueriesGQL
      .UpdateDatasetQa[IO]
      .execute(datasetId, qaFields.qaState.orUnassign, qaFields.comment.orUnassign)
      .void
      .onError:
        case e => Logger[IO].error(e)(s"Error updating dataset QA state for $datasetId")

  protected def onDatasetQaChange(
    visits:             View[Option[ExecutionVisits]],
    datasetIdsInFlight: View[HashSet[Dataset.Id]]
  )(using
    FetchClient[IO, ObservationDB],
    ToastCtx[IO],
    Logger[IO]
  ): Dataset.Id => EditableQaFields => Callback =
    datasetId =>
      qaFields =>
        visits.toOptionView.map { visits =>
          datasetIdsInFlight.mod(_ + datasetId) >>
            updateDatasetQa(datasetId, qaFields)
              .flatMap: _ =>
                (datasetQaView(visits, datasetId).set(qaFields) >>
                  datasetIdsInFlight.mod(_ - datasetId))
                  .to[IO]
              .handleErrorWith: e =>
                datasetIdsInFlight.async.mod(_ - datasetId) >>
                  ToastCtx[IO].showToast(
                    s"Error updating dataset QA state for $datasetId: ${e.getMessage}",
                    Message.Severity.Error,
                    sticky = true
                  )
              .runAsync
        }.orEmpty // If there are no visits, there's nothing to change.
