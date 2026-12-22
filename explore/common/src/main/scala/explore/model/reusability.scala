// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.model

import cats.Eq
import cats.data.NonEmptyChain
import cats.syntax.all.*
import clue.PersistentClientStatus
import explore.data.KeyedIndexedList
import explore.model.ScienceRequirements.*
import explore.model.enums.AgsState
import explore.model.enums.GroupWarning
import explore.model.enums.SelectedPanel
import explore.model.itc.ItcExposureTime
import explore.model.itc.ItcQueryProblem
import explore.model.itc.ItcTarget
import explore.model.itc.ItcTargetProblem
import explore.modes.ConfigSelection
import explore.modes.InstrumentOverrides
import explore.modes.ItcInstrumentConfig
import explore.utils.OdbRestClient
import japgolly.scalajs.react.ReactCats.*
import japgolly.scalajs.react.Reusability
import lucuma.ags.AgsParams
import lucuma.ags.GuideStarCandidate
import lucuma.ags.GuideStarId
import lucuma.catalog.AngularSize
import lucuma.catalog.BlindOffsetCandidate
import lucuma.catalog.CatalogTargetResult
import lucuma.core.enums.AltairMode
import lucuma.core.geom.OffsetGenerator
import lucuma.core.geom.ShapePolygon
import lucuma.core.geom.offsets.OffsetPosition
import lucuma.core.math.Angle
import lucuma.core.math.Arc
import lucuma.core.math.Offset
import lucuma.core.math.SignalToNoise
import lucuma.core.math.WavelengthDither
import lucuma.core.model.Configuration
import lucuma.core.model.ExposureTimeMode
import lucuma.core.model.PosAngleConstraint
import lucuma.core.model.TimingWindow
import lucuma.core.model.Tracking
import lucuma.core.model.group.GroupConstraints
import lucuma.itc.AltairParameters
import lucuma.itc.ItcCcd
import lucuma.itc.client.GraphResult
import lucuma.schemas.ObservationDB.Enums.Existence
import lucuma.schemas.model.*
import lucuma.ui.reusability.given
import lucuma.ui.sequence.SequenceRow
import lucuma.ui.undo.UndoStacks

/**
 * Reusability instances for model classes
 */
object reusability:
  // Model
  given Reusability[ProgramSummaries]                                         = Reusability.byEq
  given Reusability[ItcTarget]                                                = Reusability.byEq
  given Reusability[ItcTargetProblem]                                         = Reusability.byEq
  given Reusability[ItcQueryProblem]                                          = Reusability.byEq
  given Reusability[PersistentClientStatus]                                   = Reusability.byEq
  given Reusability[AsterismVisualOptions]                                    = Reusability.byEq
  given Reusability[ExpandedIds]                                              = Reusability.byEq
  given Reusability[RootModel]                                                = Reusability.byEq
  given idListReuse[Id, A: Reusability]: Reusability[KeyedIndexedList[Id, A]] =
    Reusability.by(_.toList)

  given Reusability[ObsIdSet]                  = Reusability.byEq
  given Reusability[Proposal]                  = Reusability.byEq
  given Reusability[ProposalType]              = Reusability.byEq
  given Reusability[TargetEditObsInfo]         = Reusability.byEq
  given Reusability[TargetIdSet]               = Reusability.byEq
  given Reusability[TargetWithId]              = Reusability.byEq
  given Reusability[TargetWithObs]             = Reusability.byEq
  given Reusability[ConstraintGroup]           = Reusability.byEq
  given Reusability[Observation]               = Reusability.byEq
  given Reusability[Attachment]                = Reusability.byEq
  given Reusability[ProposalSummaryGeneration] = Reusability.byEq
  given Reusability[ProgramInfo]               = Reusability.byEq
  given Reusability[ProgramDetails]            = Reusability.byEq
  given Reusability[Execution]                 = Reusability.byEq
  given Reusability[ScorpioBlockTimeline.Step] = Reusability.byEq
  given Reusability[BandedProgramTime]         = Reusability.byEq
  given Reusability[Group]                     = Reusability.byEq
  given Reusability[GroupConstraints]          = Reusability.byEq
  given Reusability[GroupWarning]              = Reusability.byEq
  given Reusability[BlindOffset]               = Reusability.byEq
  given [V: Eq]: Reusability[Perishable[V]]    = Reusability.byEq

  /**
   */
  given Reusability[PosAngleConstraint] = Reusability.byEq

  // Undo
  given undoStacksReuse[F[_], M]: Reusability[UndoStacks[F, M]] =
    Reusability.by(s => (s.undo.length, s.redo.length, s.working))

  given undoStacksMapReuse[F[_], K, M]: Reusability[Map[K, UndoStacks[F, M]]] =
    Reusability.by[Map[K, UndoStacks[F, M]], Int](_.size) && Reusability[Map[K, UndoStacks[F, M]]](
      (a, b) =>
        a.forall { case (k, stacksA) =>
          b.get(k).exists(stacksB => undoStacksReuse.test(stacksA, stacksB))
        }
    )

  given modelUndoStacksReuse[F[_]]: Reusability[ModelUndoStacks[F]] = Reusability.byEq

  given [A: Eq]: Reusability[Arc[A]]                                   = Reusability.byEq
  given Reusability[Progress]                                          = Reusability.byEq
  given Reusability[AngularSize]                                       = Reusability.byEq
  given Reusability[BlindOffsetCandidate]                              = Reusability.byEq
  given Reusability[CatalogTargetResult]                               = Reusability.byEq
  given Reusability[BasicConfiguration]                                = Reusability.byEq
  given Reusability[TargetVisualization]                               = Reusability.byEq
  given Reusability[InstrumentConfigAndItcResult]                      = Reusability.byEq
  given Reusability[GuideStarId]                                       = Reusability.byEq
  // Catalog stars by id; observation targets in full, as they may move or change brightness.
  given Reusability[GuideStarCandidate]                                =
    Reusability((a, b) => if a.id.isObservationTarget then a === b else a.id === b.id)
  given Reusability[ShapePolygon]                                      = Reusability.byEq
  given patrolFieldsReuse: Reusability[Map[Angle, List[ShapePolygon]]] = Reusability.byEq
  given Reusability[OffsetPosition]                                    = Reusability.byEq
  given Reusability[AgsParams]                                         = Reusability.byEq
  given Reusability[AgsState]                                          = Reusability.byEq
  given Reusability[ObsConfiguration]                                  = Reusability.byEq
  given Reusability[ConfigurationForVisualization]                     = Reusability.byEq
  given Reusability[Existence]                                         = Reusability.byEq
  given Reusability[ItcExposureTime]                                   = Reusability.byEq
  given Reusability[ItcInstrumentConfig]                               = Reusability.byEq
  given Reusability[ConfigSelection]                                   = Reusability.byEq
  given Reusability[CentralWavelength]                                 = Reusability.byEq
  given Reusability[Tracking]                                          = Reusability.byEq
  given Reusability[ObservationTargets]                                = Reusability.byEq
  given Reusability[ObservationTargetsCoordinatesAt]                   = Reusability.byEq
  given Reusability[RegionOrTrackingMap]                               = Reusability.byEq
  given Reusability[TargetWithOptId]                                   = Reusability.byEq
  given Reusability[GlobalPreferences]                                 = Reusability.byEq
  given Reusability[AGSVisibility]                                     = Reusability.byEq
  given Reusability[SelectedPanel]                                     = Reusability.byEq
  given Reusability[Configuration]                                     = Reusability.byEq
  given Reusability[ConfigurationRequest]                              = Reusability.byEq
  given Reusability[TimingWindow]                                      = Reusability.byEq
  given Reusability[ApiKey]                                            = Reusability.byEq
  given Reusability[SignalToNoise]                                     = Reusability.byEq
  given Reusability[ScienceRequirements.Spectroscopy]                  = Reusability.byEq
  given Reusability[ScienceRequirements.Imaging]                       = Reusability.byEq
  given Reusability[ScienceRequirements]                               = Reusability.byEq
  given Reusability[Transformation]                                    = Reusability.byEq
  given [F[_]]: Reusability[OdbRestClient[F]]                          = Reusability.by(_.authToken)
  given Reusability[ProgramNote]                                       = Reusability.byEq
  given Reusability[ProgramUser]                                       = Reusability.byEq
  given Reusability[UserInvitation]                                    = Reusability.byEq
  given Reusability[IsActive]                                          = Reusability.byEq
  given Reusability[PAProperties]                                      = Reusability.byEq
  given Reusability[GraphResult]                                       = Reusability.byEq
  given Reusability[ItcCcd]                                            = Reusability.byEq
  given Reusability[PartnerSplit]                                      = Reusability.byEq
  given Reusability[CallForProposal]                                   = Reusability.byEq
  given Reusability[CategoryAllocationList]                            = Reusability.byEq
  given Reusability[InstrumentOverrides]                               = Reusability.byEq
  given Reusability[SignalToNoiseModeInfo]                             = Reusability.byEq
  given Reusability[TimeAndCountModeInfo]                              = Reusability.byEq
  given [A: Reusability]: Reusability[NonEmptyChain[A]]                = Reusability.by(_.toNonEmptyList)
  given Reusability[WavelengthDither]                                  = Reusability.byEq
  given Reusability[Map[AltairMode, AltairParameters]]                 = Reusability.byEq
  given Reusability[ExposureTimeMode]                                  = Reusability.byEq
  given [A]: Reusability[Offset.Component[A]]                          = Reusability.byEq
  given Reusability[ImagingVariant]                                    = Reusability.byEq
  given Reusability[ImagingPattern]                                    = Reusability.byEq
  given Reusability[OffsetGenerator]                                   = Reusability.byEq

  given reuseGmosNorthImagingFilter: Reusability[ObservingMode.GmosNorthImaging.ImagingFilter] =
    Reusability.byEq
  given reuseGmosSouthImagingFilter: Reusability[ObservingMode.GmosSouthImaging.ImagingFilter] =
    Reusability.byEq

  given Reusability[ObservingMode.Flamingos2Imaging.ImagingFilter] = Reusability.byEq

  given gnirsImagingFilterReuse: Reusability[ObservingMode.GnirsImaging.ImagingFilter] =
    Reusability.byEq

  given Reusability[ObservingMode] = Reusability.byEq

  // Since we extend the hierarchy here, we need to provide this instance manually
  given [D: Eq]: Reusability[SequenceRow[D]] = Reusability:
    case (a: SequenceRow.FutureStep[D], b: SequenceRow.FutureStep[D])                         => a === b
    case (a: SequenceRow.Executed.ExecutedStep[D], b: SequenceRow.Executed.ExecutedStep[D])   =>
      a === b
    case (a: SequenceRow.Executed.ExecutedVisit[D], b: SequenceRow.Executed.ExecutedVisit[D]) =>
      a === b
    case (_, _)                                                                               => false
