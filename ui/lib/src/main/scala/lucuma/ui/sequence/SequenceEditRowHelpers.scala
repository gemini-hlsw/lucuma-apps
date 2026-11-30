// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.ui.sequence

import cats.Endo
import cats.data.NonEmptyList
import cats.effect.IO
import cats.syntax.all.*
import crystal.react.syntax.effect.*
import eu.timepit.refined.types.numeric.PosInt
import japgolly.scalajs.react.*
import lucuma.core.enums.Breakpoint
import lucuma.core.enums.Flamingos2WindowCover
import lucuma.core.enums.GhostBinning
import lucuma.core.enums.GhostReadMode
import lucuma.core.enums.GnirsReadMode
import lucuma.core.enums.ObserveClass
import lucuma.core.enums.OffsetPurpose
import lucuma.core.enums.SequenceType
import lucuma.core.enums.StepGuideState
import lucuma.core.math.Angle
import lucuma.core.math.Offset
import lucuma.core.math.Wavelength
import lucuma.core.model.sequence.Atom
import lucuma.core.model.sequence.Step
import lucuma.core.model.sequence.StepConfig
import lucuma.core.model.sequence.StepEstimate
import lucuma.core.model.sequence.TelescopeConfig
import lucuma.core.model.sequence.flamingos2.Flamingos2DynamicConfig
import lucuma.core.model.sequence.ghost.GhostDetector
import lucuma.core.model.sequence.gmos
import lucuma.core.model.sequence.gnirs.GnirsDynamicConfig
import lucuma.core.model.sequence.igrins2.Igrins2DynamicConfig
import lucuma.core.util.TimeSpan
import lucuma.react.pragmaticdnd.Edge
import lucuma.react.table.*
import lucuma.ui.table.*
import monocle.Focus
import monocle.Lens

trait SequenceEditRowHelpers[D, T, R <: SequenceRow[D], TM <: SequenceTableMeta[D], CM, TF](
  getStepFromRow: T => Option[R]
) extends SequenceEditOptics[D]:

  protected type CellContextType[A] =
    CellContext[Expandable[HeaderOrRow[SequenceHeaderContext[D], T]], A, TM, ?, TF, ?, ?]

  extension (row: Expandable[HeaderOrRow[SequenceHeaderContext[D], T]])
    protected def getStep: Option[R] =
      row.value.toOption.flatMap(row => getStepFromRow(row))

  extension [A](cellContext: CellContextType[A])
    protected def getStep: Option[R] =
      cellContext.row.original.getStep

    protected def getFutureStep: Option[SequenceRow.FutureStep[D]] =
      cellContext.getStep.collect:
        case SequenceRow.futureStep(fs) => fs

    protected def isRowEditing: Boolean =
      (for
        seqType <- cellContext.getStep.flatMap(_.sequenceType)
        ctx     <- cellContext.table.options.meta.map(_.editContexts.forSequenceType(seqType))
      yield ctx.isEditing.get.value).getOrElse(false)

  extension (gcal: StepConfig.Gcal)
    protected def shortName: String =
      val lampName =
        gcal.lamp.fold(_.shortName, _.toSortedSet.toList.map(_.shortName).mkString("+"))
      List(lampName, gcal.filter.shortName, gcal.shutter.shortName, gcal.diffuser.shortName)
        .mkString(", ")

    protected def longName: String =
      val lampName = gcal.lamp.fold(_.longName, _.toSortedSet.toList.map(_.longName).mkString("+"))
      List(lampName, gcal.filter.longName, gcal.shutter.longName, gcal.diffuser.longName)
        .mkString(", ")

  protected def handleSeqTypeRowEditAsync[A](
    c:       CellContextType[A],
    seqType: SequenceType
  )(rowEdit: IO[Endo[List[Atom[D]]]]): Callback =
    c.table.options.meta.foldMap: meta =>
      rowEdit
        .flatMap: mod =>
          meta.editContexts.seqTypeMod(seqType)(mod).toAsync
        .runAsyncAndForget

  protected def handleAllSeqTypesRowEditAsync[A](c: CellContextType[A])(
    rowEdit: SequenceType => IO[Endo[List[Atom[D]]]]
  ): Callback =
    handleSeqTypeRowEditAsync(c, SequenceType.Acquisition)(rowEdit(SequenceType.Acquisition)) >>
      handleSeqTypeRowEditAsync(c, SequenceType.Science)(rowEdit(SequenceType.Science))

  protected def handleSeqTypeRowEdit[A](c: CellContextType[A], seqType: SequenceType)(
    rowEdit: Endo[List[Atom[D]]]
  ): Callback =
    c.table.options.meta.foldMap:
      _.editContexts.seqTypeMod(seqType)(rowEdit)

  protected def handleRowEdit[A](c: CellContextType[A])(rowEdit: Endo[List[Atom[D]]]): Callback =
    c.getFutureStep.foldMap: futureStep =>
      handleSeqTypeRowEdit(c, futureStep.seqType)(rowEdit)

  protected def handleRowValueEdit[A, B](
    c: CellContextType[A]
  )(rowEdit: Step.Id => B => Endo[List[Atom[D]]])(value: Option[B]): Callback =
    (c.getFutureStep, value).tupled.foldMap: (futureStep, v) =>
      handleSeqTypeRowEdit(c, futureStep.seqType)(rowEdit(futureStep.stepId)(v))

  // GNIRS derives the read mode from the exposure time. A read mode still matching the old
  // exposure follows the new one.
  private def gnirsExposureReplace(exposure: TimeSpan): Endo[GnirsDynamicConfig] = cfg =>
    val readMode: GnirsReadMode =
      if cfg.readMode === GnirsReadMode.forExposureTime(cfg.exposure)
      then GnirsReadMode.forExposureTime(exposure)
      else cfg.readMode
    cfg.copy(exposure = exposure, readMode = readMode)

  // Follow this template for other fields
  protected val exposureReplace: Step.Id => TimeSpan => Endo[List[Atom[D]]] =
    modifyStep: exposure =>
      combineOptionalsReplace(
        gmosNorth.andThen(gmos.DynamicConfig.GmosNorth.exposure),
        gmosSouth.andThen(gmos.DynamicConfig.GmosSouth.exposure),
        flamingos2.andThen(Flamingos2DynamicConfig.exposure),
        igrins2.andThen(Igrins2DynamicConfig.exposure)
      )(exposure).andThen(gnirs.modify(gnirsExposureReplace(exposure)))

  // Coadds for GNIRS.
  protected val coaddsReplace: Step.Id => PosInt => Endo[List[Atom[D]]] =
    modifyStep(gnirs.andThen(GnirsDynamicConfig.coadds).replace)

  protected val gnirsReadModeReplace: Step.Id => GnirsReadMode => Endo[List[Atom[D]]] =
    modifyStep(gnirs.andThen(GnirsDynamicConfig.readMode).replace)

  protected val flamingos2WindowCoverReplace
    : Step.Id => Option[Flamingos2WindowCover] => Endo[List[Atom[D]]] =
    modifyStep(flamingos2.andThen(Flamingos2DynamicConfig.windowCover).replace)

  protected val gmosWavelengthReplace: Step.Id => Wavelength => Endo[List[Atom[D]]] =
    modifyStep:
      combineOptionalsReplace(
        gmosNorth
          .andThen(gmos.DynamicConfig.GmosNorth.gratingConfig)
          .some
          .andThen(gmos.GmosGratingConfig.North.wavelength),
        gmosSouth
          .andThen(gmos.DynamicConfig.GmosSouth.gratingConfig)
          .some
          .andThen(gmos.GmosGratingConfig.South.wavelength)
      )

  // p/q and guiding live in the telescope config, which is not instrument specific.
  private val stepTelescopeConfig: Lens[Step[D], TelescopeConfig] = Step.telescopeConfig[D]

  protected val pOffsetReplace: Step.Id => Angle => Endo[List[Atom[D]]] =
    modifyStep(stepTelescopeConfig.andThen(TelescopeConfig.offset).andThen(Offset.pAngle).replace)

  protected val qOffsetReplace: Step.Id => Angle => Endo[List[Atom[D]]] =
    modifyStep(stepTelescopeConfig.andThen(TelescopeConfig.offset).andThen(Offset.qAngle).replace)

  protected val guidingReplace: Step.Id => StepGuideState => Endo[List[Atom[D]]] =
    modifyStep(stepTelescopeConfig.andThen(TelescopeConfig.guiding).replace)

  private val detectorExposure: Lens[GhostDetector, TimeSpan] =
    Focus[GhostDetector](_.exposureTime)

  private val detectorExposureCount: Lens[GhostDetector, PosInt] =
    Focus[GhostDetector](_.exposureCount)

  protected val ghostRedExposureReplace: Step.Id => TimeSpan => Endo[List[Atom[D]]] =
    modifyStep(ghostRed.andThen(detectorExposure).replace)

  protected val ghostBlueExposureReplace: Step.Id => TimeSpan => Endo[List[Atom[D]]] =
    modifyStep(ghostBlue.andThen(detectorExposure).replace)

  protected val ghostRedExposureCountReplace: Step.Id => PosInt => Endo[List[Atom[D]]] =
    modifyStep(ghostRed.andThen(detectorExposureCount).replace)

  protected val ghostBlueExposureCountReplace: Step.Id => PosInt => Endo[List[Atom[D]]] =
    modifyStep(ghostBlue.andThen(detectorExposureCount).replace)

  private val detectorReadMode: Lens[GhostDetector, GhostReadMode] =
    Focus[GhostDetector](_.readMode)

  private val detectorBinning: Lens[GhostDetector, GhostBinning] =
    Focus[GhostDetector](_.binning)

  protected val ghostRedReadModeReplace: Step.Id => GhostReadMode => Endo[List[Atom[D]]] =
    modifyStep(ghostRed.andThen(detectorReadMode).replace)

  protected val ghostBlueReadModeReplace: Step.Id => GhostReadMode => Endo[List[Atom[D]]] =
    modifyStep(ghostBlue.andThen(detectorReadMode).replace)

  protected val ghostRedBinningReplace: Step.Id => GhostBinning => Endo[List[Atom[D]]] =
    modifyStep(ghostRed.andThen(detectorBinning).replace)

  protected val ghostBlueBinningReplace: Step.Id => GhostBinning => Endo[List[Atom[D]]] =
    modifyStep(ghostBlue.andThen(detectorBinning).replace)

  protected val deleteRow: Step.Id => Endo[List[Atom[D]]] =
    stepId => atoms => extractStep(stepId)(atoms)._1

  // Inserts a copy of the row's step, with `modStep` applied to it, right below the row.
  // For executed rows, which have no place in the future sequence, the copy goes at the head.
  // When nothing remains to execute (a completed observation), the copy opens a new atom.
  private def insertCopyOfRow(row: SequenceRow[D], modStep: Endo[Step[D]])(
    targetSeqType: SequenceType
  ): IO[Endo[List[Atom[D]]]] =
    (IO.randomUUID, IO.randomUUID).mapN: (stepUuid, atomUuid) =>
      val newStepId: Step.Id      = Step.Id.fromUuid(stepUuid)
      val copyStep: Endo[Step[D]] = Step.id[D].replace(newStepId).andThen(modStep)

      row match
        case SequenceRow.futureStep(fs)   =>
          insertStep(
            copyStep(fs.step),
            nextTo = fs.stepId,
            position = Edge.Bottom
          )
        case SequenceRow.executedStep(es) =>
          val newStep: Step[D] = copyStep(
            Step(
              newStepId,
              es.stepRecord.instrumentConfig,
              es.stepRecord.stepConfig,
              es.stepRecord.telescopeConfig,
              // The ODB recomputes the estimate when the edited sequence is accepted.
              StepEstimate.Zero,
              es.stepRecord.observeClass,
              Breakpoint.Disabled
            )
          )
          atoms =>
            if row.sequenceType.contains_(targetSeqType) then
              atoms match
                case Nil          =>
                  val newAtomId: Atom.Id = Atom.Id.fromUuid(atomUuid)
                  List(Atom(newAtomId, none, NonEmptyList.one(newStep)))
                case head :: tail => Atom.steps[D].modify(newStep :: _)(head) :: tail
            else atoms
        case _                            => identity

  protected def cloneRow(row: SequenceRow[D]): SequenceType => IO[Endo[List[Atom[D]]]] =
    insertCopyOfRow(row, identity[Step[D]])

  // A dark doesn't guide and has no offsets.
  private val DarkTelescopeConfig: TelescopeConfig =
    TelescopeConfig(Offset.Zero, StepGuideState.Disabled, OffsetPurpose.Object)

  protected def insertDarkRow(row: SequenceRow[D]): SequenceType => IO[Endo[List[Atom[D]]]] =
    insertCopyOfRow(
      row,
      Step
        .stepConfig[D]
        .replace(StepConfig.Dark)
        .andThen(Step.observeClass[D].replace(ObserveClass.DayCal))
        .andThen(Step.telescopeConfig[D].replace(DarkTelescopeConfig))
    )
