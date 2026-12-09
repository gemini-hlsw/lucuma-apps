// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.ui.sequence

import cats.Eq
import cats.data.Ior
import cats.derived.*
import cats.syntax.all.*
import eu.timepit.refined.types.numeric.PosInt
import eu.timepit.refined.types.string.NonEmptyString
import lucuma.core.enums.Flamingos2WindowCover
import lucuma.core.enums.GmosAmpGain
import lucuma.core.enums.GmosAmpReadMode
import lucuma.core.enums.GnirsReadMode
import lucuma.core.enums.Igrins2FowlerSamples
import lucuma.core.enums.Instrument
import lucuma.core.enums.ObserveClass
import lucuma.core.enums.SequenceType
import lucuma.core.enums.StepGuideState
import lucuma.core.math.Angle
import lucuma.core.math.Offset
import lucuma.core.math.Wavelength
import lucuma.core.model.Attachment
import lucuma.core.model.Defined
import lucuma.core.model.sequence.*
import lucuma.core.model.sequence.flamingos2.Flamingos2DynamicConfig
import lucuma.core.model.sequence.flamingos2.Flamingos2FpuMask
import lucuma.core.model.sequence.ghost.GhostDetector
import lucuma.core.model.sequence.ghost.GhostDynamicConfig
import lucuma.core.model.sequence.gmos.GmosFpuMask
import lucuma.core.model.sequence.gmos.GmosNodAndShuffle
import lucuma.core.model.sequence.gnirs.GnirsAcquisitionMirrorMode
import lucuma.core.model.sequence.gnirs.GnirsDynamicConfig
import lucuma.core.model.sequence.igrins2.Igrins2DynamicConfig
import lucuma.core.model.sequence.scorpio.ScorpioChannelConfig
import lucuma.core.model.sequence.scorpio.ScorpioDynamicConfig
import lucuma.core.util.TimeSpan
import lucuma.core.util.Timestamp
import lucuma.core.util.TimestampInterval
import lucuma.react.table.RowId
import lucuma.schemas.model.PeakPixel
import lucuma.schemas.model.StepRecord
import lucuma.schemas.model.Visit
import monocle.Focus
import monocle.Lens
import monocle.Prism
import monocle.macros.GenPrism

/**
 * A row of a sequence table. It can be one of:
 *   - `FutureStep`
 *   - `Executed`:
 *     - `ExecutedVisit`
 *     - `ExecutedStep`
 * We usually want to group executed steps by visits in the tables, thus dedicating an (expandable)
 * row to the visit.
 */
sealed trait SequenceRow[+D]:
  def id: Ior[Visit.Id, Step.Id] // Executed steps have both.
  protected def instrumentConfig: Option[D]
  def stepConfig: Option[StepConfig]
  def telescopeConfig: Option[TelescopeConfig]
  def isFinished: Boolean
  def stepEstimate: Option[StepEstimate]
  def signalToNoise: Option[SignalToNoiseValue]
  def peakPixel: Option[PeakPixel]
  def sequenceType: Option[SequenceType]
  def observeClass: Option[ObserveClass]

  lazy val rowId: RowId = RowId:
    id match
      case Ior.Left(visitId)         => visitId.toString
      case Ior.Right(stepId)         => stepId.toString
      case Ior.Both(visitId, stepId) => s"$visitId-$stepId"

  lazy val selectableRowId: Option[SelectedRowId] = id match
    case Ior.Left(visitId)         => none
    case Ior.Right(stepId)         => SelectedRowId.forFutureStep(stepId).some
    case Ior.Both(visitId, stepId) => SelectedRowId(visitId.some, stepId).some

  lazy val instrument: Option[Instrument] = instrumentConfig.map:
    case gmos.DynamicConfig.GmosNorth(_, _, _, _, _, _, _)     => Instrument.GmosNorth
    case gmos.DynamicConfig.GmosSouth(_, _, _, _, _, _, _)     => Instrument.GmosSouth
    case Flamingos2DynamicConfig(_, _, _, _, _, _, _, _, _, _) => Instrument.Flamingos2
    case GnirsDynamicConfig(_, _, _, _, _, _, _, _, _)         => Instrument.Gnirs
    case Igrins2DynamicConfig(_)                               => Instrument.Igrins2
    case GhostDynamicConfig(_, _, _, _)                        => Instrument.Ghost
    case _: ScorpioDynamicConfig                               => Instrument.Scorpio

  lazy val stepTypeDisplay: Option[StepTypeDisplay] =
    stepConfig.flatMap(StepTypeDisplay.fromStepConfig)

  lazy val gcal: Option[StepConfig.Gcal] = stepConfig.flatMap(sc => StepConfig.gcal.getOption(sc))

  lazy val offset: Option[Offset] = telescopeConfig.map(_.offset)

  /** Whether the step nods and shuffles, when its sequence does. */
  lazy val nodsAndShuffles: Boolean =
    stepConfig.exists(config => observeClass.exists(GmosNodAndShuffle.appliesTo(config, _)))

  lazy val guiding: Option[StepGuideState] = telescopeConfig.map(_.guiding)
  lazy val hasGuiding: Boolean             = guiding.contains_(StepGuideState.Enabled)

  lazy val wavelength: Option[Wavelength] = instrumentConfig.flatMap:
    case gn @ gmos.DynamicConfig.GmosNorth(_, _, _, _, _, _, _)     =>
      if isBiasOrDark then gmosGratingWavelength else gn.centralWavelength
    case gs @ gmos.DynamicConfig.GmosSouth(_, _, _, _, _, _, _)     =>
      if isBiasOrDark then gmosGratingWavelength else gs.centralWavelength
    case f2 @ Flamingos2DynamicConfig(_, _, _, _, _, _, _, _, _, _) =>
      f2.centralWavelength.some.filterNot(_ => isDark)
    case g @ GnirsDynamicConfig(_, _, _, _, _, _, _, _, _)          => g.centralWavelength.some
    case Igrins2DynamicConfig(_)                                    => none
    case GhostDynamicConfig(_, _, _, _)                             => none
    case _: ScorpioDynamicConfig                                    => none

  lazy val gmosGratingWavelength: Option[Wavelength] = instrumentConfig.flatMap:
    case gmos.DynamicConfig.GmosNorth(gratingConfig = grating) => grating.map(_.wavelength)
    case gmos.DynamicConfig.GmosSouth(gratingConfig = grating) => grating.map(_.wavelength)
    case _                                                     => none

  lazy val exposureTime: Option[TimeSpan] = instrumentConfig.flatMap:
    case gmos.DynamicConfig.GmosNorth(exposure = exposure) => exposure.some
    case gmos.DynamicConfig.GmosSouth(exposure = exposure) => exposure.some
    case Flamingos2DynamicConfig(exposure = exposure)      => exposure.some
    case GnirsDynamicConfig(exposure = exposure)           => exposure.some
    case Igrins2DynamicConfig(exposure)                    => exposure.some
    // We pick the longest time from both sensors
    case g @ GhostDynamicConfig(_, _, _, _)                => g.totalExposureTime.some
    case s: ScorpioDynamicConfig                           => s.totalExposureTime.some
    case _                                                 => none

  lazy val coadds: Option[PosInt] = instrumentConfig.flatMap:
    case GnirsDynamicConfig(coadds = coadds) => coadds.some
    case _                                   => none

  lazy val totalExposureTime: Option[TimeSpan] = instrumentConfig
    .collect:
      case GnirsDynamicConfig(exposure, coadds, _, _, _, _, _, _, readMode)  =>
        (exposure +| readMode.readoutTimePerCoadd) *| coadds.value
      case Flamingos2DynamicConfig(exposure = exposure, readMode = readMode) =>
        exposure +| readMode.readoutTime
    .orElse(exposureTime)

  // There's no unified grating type, so we return a string.
  lazy val gratingName: Option[String] = instrumentConfig.flatMap:
    case gmos.DynamicConfig.GmosNorth(gratingConfig = grating) => grating.map(_.grating.shortName)
    case gmos.DynamicConfig.GmosSouth(gratingConfig = grating) => grating.map(_.grating.shortName)
    case Flamingos2DynamicConfig(disperser = disperser)        =>
      disperser.map(_.shortName)
    case GnirsDynamicConfig(acquisitionMirror = acqMirror)     =>
      GnirsAcquisitionMirrorMode.out.getOption(acqMirror).map(_.grating.shortName)
    case Igrins2DynamicConfig(_)                               => none
    case GhostDynamicConfig(_, _, _, _)                        => none
    case s: ScorpioDynamicConfig                               => s.disperser.name.some

  private lazy val isBiasOrDark: Boolean = stepConfig.exists:
    case StepConfig.Bias | StepConfig.Dark => true
    case _                                 => false

  // FPU and filter don't apply to biases and darks, so their cells stay empty. GMOS keeps the
  // grating λ, but not the one derived from the filter.
  private lazy val isDark: Boolean = stepConfig.contains_(StepConfig.Dark)

  private def gmosFpuName[T](
    fpu:         Option[GmosFpuMask[T]],
    builtinName: T => String
  ): Option[String] =
    fpu match
      case _ if isBiasOrDark                      => none
      case Some(GmosFpuMask.Builtin(builtin))     => builtinName(builtin).some
      case Some(GmosFpuMask.Custom(_, slitWidth)) => s"${slitWidth.shortName} Custom Mask".some
      case None                                   => "Imaging".some

  // There's no unified FPU type, so we return a string.
  lazy val fpuName: Option[String] = instrumentConfig.flatMap:
    case gmos.DynamicConfig.GmosNorth(fpu = fpu) =>
      gmosFpuName(fpu, _.longName)
    case gmos.DynamicConfig.GmosSouth(fpu = fpu) =>
      gmosFpuName(fpu, _.longName)
    case _: Flamingos2DynamicConfig if isDark    => none
    case Flamingos2DynamicConfig(fpu = fpu)      =>
      fpu match
        case Flamingos2FpuMask.Builtin(builtin)     => builtin.longName.some
        case Flamingos2FpuMask.Custom(_, slitWidth) => slitWidth.longName.some
        case Flamingos2FpuMask.Imaging              => "Imaging".some
    case GnirsDynamicConfig(fpu = fpu)           =>
      fpu.fold(slit => slit.longName.some, ifu => ifu.shortName.some, other => other.shortName.some)
    case s: ScorpioDynamicConfig                 =>
      s.fpu.longSlit.map: fpu =>
        s"${Angle.signedDecimalArcseconds.get(fpu.slitWidth).setScale(2, BigDecimal.RoundingMode.HALF_UP)}\""
    case _                                       =>
      none

  lazy val fpuMaskId: Option[String] = instrumentConfig.flatMap:
    case Flamingos2DynamicConfig(fpu = Flamingos2FpuMask.Builtin(builtin)) => builtin.maskId
    case _                                                                 => none

  lazy val fpuCustomMaskAttachmentId: Option[Attachment.Id] = instrumentConfig.collect:
    case gmos.DynamicConfig.GmosNorth(fpu = Some(GmosFpuMask.Custom(Defined(id), _))) => id
    case gmos.DynamicConfig.GmosSouth(fpu = Some(GmosFpuMask.Custom(Defined(id), _))) => id
    case Flamingos2DynamicConfig(fpu = Flamingos2FpuMask.Custom(Defined(id), _))      => id

  lazy val deckerName: Option[String] = instrumentConfig.flatMap:
    case Flamingos2DynamicConfig(decker = decker) => decker.shortName.some
    case GnirsDynamicConfig(decker = decker)      => decker.shortName.some
    case _                                        => none

  lazy val deckerLongName: Option[String] = instrumentConfig.collect:
    case GnirsDynamicConfig(decker = decker) => decker.longName

  // There's no unified filter type, so we return a string.
  lazy val filterName: Option[String] = instrumentConfig.flatMap:
    case gmos.DynamicConfig.GmosNorth(filter = filter) =>
      filter.map(_.shortName).filterNot(_ => isBiasOrDark)
    case gmos.DynamicConfig.GmosSouth(filter = filter) =>
      filter.map(_.shortName).filterNot(_ => isBiasOrDark)
    case Flamingos2DynamicConfig(filter = filter)      => filter.shortName.some.filterNot(_ => isDark)
    case GnirsDynamicConfig(filter = filter)           => filter.shortName.some
    case Igrins2DynamicConfig(_)                       => none
    case GhostDynamicConfig(_, _, _, _)                => none
    case _: ScorpioDynamicConfig                       => none

  lazy val readoutXBin: Option[String] = instrumentConfig.collect:
    case gmos.DynamicConfig.GmosNorth(readout = readout) => readout.xBin.shortName
    case gmos.DynamicConfig.GmosSouth(readout = readout) => readout.xBin.shortName

  lazy val readoutYBin: Option[String] = instrumentConfig.collect:
    case gmos.DynamicConfig.GmosNorth(readout = readout) => readout.yBin.shortName
    case gmos.DynamicConfig.GmosSouth(readout = readout) => readout.yBin.shortName

  lazy val gmosReadMode: Option[(GmosAmpReadMode, GmosAmpGain)] = instrumentConfig.collect:
    case gmos.DynamicConfig.GmosNorth(readout = readout) => (readout.ampReadMode, readout.ampGain)
    case gmos.DynamicConfig.GmosSouth(readout = readout) => (readout.ampReadMode, readout.ampGain)

  lazy val readMode: Option[String] = instrumentConfig.collect:
    case Flamingos2DynamicConfig(readMode = readMode) => readMode.shortName
    case GnirsDynamicConfig(readMode = readMode)      => readMode.shortName

  // Outer `None` for non-Flamingos 2 steps; inner `None` means the cover is set automatically.
  lazy val flamingos2WindowCover: Option[Option[Flamingos2WindowCover]] =
    instrumentConfig.collect:
      case Flamingos2DynamicConfig(windowCover = windowCover) => windowCover

  lazy val gnirsReadMode: Option[GnirsReadMode] = instrumentConfig.collect:
    case GnirsDynamicConfig(readMode = readMode) => readMode

  lazy val fowlerSamples: Option[String] = instrumentConfig.collect:
    case ig2: Igrins2DynamicConfig =>
      ig2.fowlerSamples match
        case Igrins2FowlerSamples.One     => "1"
        case Igrins2FowlerSamples.Two     => "2"
        case Igrins2FowlerSamples.Four    => "4"
        case Igrins2FowlerSamples.Eight   => "8"
        case Igrins2FowlerSamples.Sixteen => "16"

  lazy val roi: Option[String] = instrumentConfig.collect:
    case gmos.DynamicConfig.GmosNorth(roi = roi) => roi.shortName
    case gmos.DynamicConfig.GmosSouth(roi = roi) => roi.shortName

  lazy val ghostRed: Option[GhostDetector] = instrumentConfig.collect:
    case GhostDynamicConfig(red = red) => red.value

  lazy val ghostBlue: Option[GhostDetector] = instrumentConfig.collect:
    case GhostDynamicConfig(blue = blue) => blue.value

  lazy val scorpioG: Option[ScorpioChannelConfig.Vis] = instrumentConfig.flatMap:
    case s: ScorpioDynamicConfig => s.g
    case _                       => none

  lazy val scorpioR: Option[ScorpioChannelConfig.Vis] = instrumentConfig.flatMap:
    case s: ScorpioDynamicConfig => s.r
    case _                       => none

  lazy val scorpioI: Option[ScorpioChannelConfig.Vis] = instrumentConfig.flatMap:
    case s: ScorpioDynamicConfig => s.i
    case _                       => none

  lazy val scorpioZ: Option[ScorpioChannelConfig.Vis] = instrumentConfig.flatMap:
    case s: ScorpioDynamicConfig => s.z
    case _                       => none

object SequenceRow:
  case class FutureStep[+D](
    step:          Step[D],
    atomId:        Atom.Id,
    firstOf:       Option[Int],
    signalToNoise: Option[SignalToNoiseValue],
    peakPixel:     Option[PeakPixel],
    seqType:       SequenceType
  ) extends SequenceRow[D]:
    val id               = Ior.right(step.id)
    val instrumentConfig = step.instrumentConfig.some
    val stepConfig       = step.stepConfig.some
    val telescopeConfig  = step.telescopeConfig.some
    val sequenceType     = seqType.some
    val observeClass     = step.observeClass.some
    val breakpoint       = step.breakpoint
    val isFinished       = false
    val stepEstimate     = step.estimate.some
    export step.{id => stepId}

  object FutureStep:
    def fromAtom[D](
      atom:          Atom[D],
      signalToNoise: Option[NonEmptyString] => D => Option[SignalToNoiseValue],
      peakPixel:     Option[NonEmptyString] => D => Option[PeakPixel],
      seqType:       SequenceType
    ): List[FutureStep[D]] =
      val atomSignalToNoise = signalToNoise(atom.description)
      val atomPeakPixel     = peakPixel(atom.description)
      FutureStep(
        atom.steps.head,
        atom.id,
        atom.steps.length.some.filter(_ > 1),
        atom.steps.head.getSignalToNoise(atomSignalToNoise),
        atom.steps.head.getPeakPixel(atomPeakPixel),
        seqType
      ) +: atom.steps.tail.map: step =>
        SequenceRow.FutureStep(
          step,
          atom.id,
          none,
          step.getSignalToNoise(atomSignalToNoise),
          step.getPeakPixel(atomPeakPixel),
          seqType
        )

    def fromAtoms[D](
      atoms:         List[Atom[D]],
      signalToNoise: Option[NonEmptyString] => D => Option[SignalToNoiseValue],
      peakPixel:     Option[NonEmptyString] => D => Option[PeakPixel],
      seqType:       SequenceType
    ): List[FutureStep[D]] =
      atoms.flatMap(fromAtom(_, signalToNoise, peakPixel, seqType))

    given [D: Eq]: Eq[FutureStep[D]] = Eq.derived

    def step[D]: Lens[FutureStep[D], Step[D]] = Focus[FutureStep[D]](_.step)

  sealed abstract class Executed[+D] extends SequenceRow[D]:
    val isFinished   = true
    val stepEstimate = none

    def interval: Option[TimestampInterval]

  object Executed:
    case class ExecutedVisit[+D](
      visit:         Visit[D],
      signalToNoise: Option[SignalToNoiseValue],
      peakPixel:     Option[PeakPixel]
    ) extends Executed[D]:
      val id               = Ior.left(visit.id)
      val instrumentConfig = none
      val stepConfig       = none
      val telescopeConfig  = none
      val sequenceType     = none
      val observeClass     = none
      export visit.{effectiveTime, id => visitId, interval}

    object ExecutedVisit:
      given [D]: Eq[ExecutedVisit[D]] = Eq.derived

    case class ExecutedStep[+D](
      visitId:       Visit.Id,
      stepRecord:    StepRecord[D],
      signalToNoise: Option[SignalToNoiseValue],
      peakPixel:     Option[PeakPixel]
    ) extends Executed[D]:
      val id               = Ior.both(visitId, stepRecord.id)
      val instrumentConfig = stepRecord.instrumentConfig.some
      val stepConfig       = stepRecord.stepConfig.some
      val telescopeConfig  = stepRecord.telescopeConfig.some
      val sequenceType     = stepRecord.observeClass match
        case ObserveClass.Acquisition => SequenceType.Acquisition.some
        case _                        => SequenceType.Science.some
      val observeClass     = stepRecord.observeClass.some
      export stepRecord.{datasets, executionState, id => stepId, interval, qaState}

    object ExecutedStep:
      given [D]: Eq[ExecutedStep[D]] = Eq.derived

  given [D: Eq]: Eq[SequenceRow[D]] = Eq.instance:
    case (a: FutureStep[D], b: FutureStep[D])                         => a === b
    case (a: Executed.ExecutedVisit[D], b: Executed.ExecutedVisit[D]) => a === b
    case (a: Executed.ExecutedStep[D], b: Executed.ExecutedStep[D])   => a === b
    case _                                                            => false

  def futureStep[D]: Prism[SequenceRow[D], FutureStep[D]]                =
    GenPrism[SequenceRow[D], FutureStep[D]]
  def executedVisit[D]: Prism[SequenceRow[D], Executed.ExecutedVisit[D]] =
    GenPrism[SequenceRow[D], Executed.ExecutedVisit[D]]
  def executedStep[D]: Prism[SequenceRow[D], Executed.ExecutedStep[D]]   =
    GenPrism[SequenceRow[D], Executed.ExecutedStep[D]]
