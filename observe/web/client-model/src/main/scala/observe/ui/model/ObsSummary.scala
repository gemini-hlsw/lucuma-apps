// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package observe.ui.model

import cats.Eq
import cats.Order.given
import cats.derived.*
import cats.syntax.all.*
import eu.timepit.refined.cats.given
import eu.timepit.refined.types.string.NonEmptyString
import io.circe.Decoder
import io.circe.HCursor
import io.circe.Json
import io.circe.generic.semiauto.*
import io.circe.refined.given
import lucuma.core.enums.CalibrationRole
import lucuma.core.enums.GnirsPrism
import lucuma.core.enums.Instrument
import lucuma.core.enums.ObservationWorkflowState
import lucuma.core.model.Attachment
import lucuma.core.model.ConstraintSet
import lucuma.core.model.Observation
import lucuma.core.model.ObservationReference
import lucuma.core.model.PosAngleConstraint
import lucuma.core.model.Program
import lucuma.core.model.sequence.gnirs.GnirsFpu
import lucuma.core.syntax.display.*
import lucuma.core.util.Timestamp
import lucuma.schemas.decoders.given
import lucuma.schemas.model.BasicConfiguration
import lucuma.ui.display.given
import monocle.Focus
import observe.ui.model.enums.ObsClass
import org.typelevel.cats.time.*

import java.time.Instant
import scala.collection.immutable.SortedMap
import scala.collection.immutable.SortedSet

case class ObsSummary(
  obsId:              Observation.Id,
  programId:          Program.Id,
  title:              String,
  subtitle:           Option[NonEmptyString],
  instrument:         Instrument,
  constraints:        ConstraintSet,
  attachmentIds:      SortedSet[Attachment.Id],
  maskNames:          SortedMap[Attachment.Id, NonEmptyString],
  observingMode:      Option[BasicConfiguration],
  isNodAndShuffle:    Boolean,
  observationTime:    Option[Instant],
  calibrationRole:    Option[CalibrationRole],
  posAngleConstraint: PosAngleConstraint,
  obsReference:       Option[ObservationReference],
  workflowState:      ObservationWorkflowState
) derives Eq:
  // The mask name for a GMOS custom mask attachment, when known.
  def maskName(attachmentId: Attachment.Id): Option[NonEmptyString] =
    maskNames.get(attachmentId)
  // TODO This code seems to be duplicated between observe an explore, we should unify.
  // See explore/model/src/main/scala/explore/model/display.scala
  // A mode with the nod and shuffle option is named as its own kind, like MOS and IFU are.
  lazy val configurationSummary: Option[String]                     =
    modeSummary.map(summary => if isNodAndShuffle then s"N&S $summary" else summary)

  private lazy val modeSummary: Option[String] =
    observingMode
      .flatMap:
        case BasicConfiguration.GmosNorthLongSlit(grating, _, fpu, _) =>
          s"${grating.shortName} ${fpu.shortName}".some
        case BasicConfiguration.GmosSouthLongSlit(grating, _, fpu, _) =>
          s"${grating.shortName} ${fpu.shortName}".some
        case BasicConfiguration.GmosNorthImaging(filters)             =>
          filters.map(_.shortName).toList.mkString(", ").some
        case BasicConfiguration.GmosSouthImaging(filters)             =>
          filters.map(_.shortName).toList.mkString(", ").some
        case BasicConfiguration.GmosNorthMos(grating, _, sw, _)       =>
          s"MOS ${grating.shortName} ${sw.shortName}".some
        case BasicConfiguration.GmosSouthMos(grating, _, sw, _)       =>
          s"MOS ${grating.shortName} ${sw.shortName}".some
        case BasicConfiguration.GmosNorthIfu(grating, _, fpu, _)      =>
          s"IFU ${grating.shortName} ${fpu.shortName}".some
        case BasicConfiguration.GmosSouthIfu(grating, _, fpu, _)      =>
          s"IFU ${grating.shortName} ${fpu.shortName}".some
        case BasicConfiguration.Flamingos2LongSlit(disperser, _, fpu) =>
          s"${disperser.shortName} ${fpu.shortName}".some
        case BasicConfiguration.Flamingos2Mos(disperser, _, sw)       =>
          s"MOS ${disperser.shortName} ${sw.shortName}".some
        case BasicConfiguration.Flamingos2Imaging(filters)            =>
          filters.map(_.shortName).toList.mkString(", ").some
        case BasicConfiguration.GnirsImaging(filters, camera)         =>
          s"${camera.shortName} ${filters.map(_.shortName).toList.mkString(", ")}".some
        case BasicConfiguration.Igrins2LongSlit                       =>
          none
        case BasicConfiguration.ScorpioLongSlit(fpu)                  =>
          fpu.shortName.some
        case BasicConfiguration.ScorpioImaging                        =>
          BasicConfiguration.ScorpioImaging.filterShortName
        case BasicConfiguration.GhostIfu(resolutionMode, _, _, _, _)  =>
          resolutionMode.shortName.some
        case BasicConfiguration.Visitor(mode, _, _, _)                =>
          mode.instrument.shortName.some
        case gnirsSpectroscopy @ BasicConfiguration.GnirsSpectroscopy(
              _,
              fpu,
              prism,
              grating,
              camera,
              cwl
            ) =>
          // For Gnirs Spectroscopy we should return this pattern:
          // GNIRS <CAM> <GRATING> @ <WAVELENGTH> <PRISM IF NOT MIRROR> <FPU><IF Altair AO:mode>
          // For example:
          // GNIRS SB 32 l/mm @ 2.23um 1" slit
          // GNIRS SB 32 l/mm @ 2.23um SXD 0.30" slit
          // GNIRS LB 111 l/mm @ 1.67um LR-IFU AO:NGS
          // GNIRS LB 111 l/mm @ 1.67um SXD 0.15" slit AO:LGS
          val prismSummary: String      = prism match
            case GnirsPrism.Mirror => ""
            case p                 => s" ${p.shortName}"
          val wavelengthSummary: String = f"${cwl.value.toMicrometers.value}%.2fµm"
          val fpuSummary: String        = fpu match
            case GnirsFpu.Spectroscopy.Slit(s) => s"${s.shortName} slit"
            case GnirsFpu.Spectroscopy.Ifu(i)  => i.shortName
          s"${camera.shortName} ${grating.longName} @ $wavelengthSummary$prismSummary $fpuSummary".some
          // For Gnirs Imaging we should return this pattern:
          // s"${filter.shortName} ${fpu.shortName} ${acqMirror.shortName} ${camera.shortName}".some
          // GNIRS Imaging:
          // GNIRS <CAM> <FILTER LIST>-band imaging <IF Altair AO: mode>
          // For example:
          // GNIRS SB J/H/K-band imaging
          // GNIRS LB K-band imaging AO:LGS+P1
        case BasicConfiguration.KeckExchange(keckInstrument, _)       =>
          keckInstrument.longName.some
        case BasicConfiguration.SubaruExchange(subaruInstrument, _)   =>
          subaruInstrument.longName.some
        case BasicConfiguration.DaytimeCalibration(_)                 =>
          "Daytime Calibration".some

  lazy val instrumentConfigurationSummary: String =
    s"${instrument.shortName} ${configurationSummary.orEmpty}"

  lazy val constraintsSummary: String =
    s"${constraints.imageQuality.toImageQuality.label} ${constraints.cloudExtinction.toCloudExtinction.label} ${constraints.skyBackground.label} ${constraints.waterVapor.label}"

  lazy val refAndId: String =
    obsReference.fold(obsId.shortName)(ref => s"${ref.label} (${obsId.shortName})")

  lazy val obsClass: ObsClass = ObsClass.fromObservation(calibrationRole, observingMode)

object ObsSummary:
  val obsId              = Focus[ObsSummary](_.obsId)
  val programId          = Focus[ObsSummary](_.programId)
  val title              = Focus[ObsSummary](_.title)
  val subtitle           = Focus[ObsSummary](_.subtitle)
  val instrument         = Focus[ObsSummary](_.instrument)
  val constraints        = Focus[ObsSummary](_.constraints)
  val attachmentIds      = Focus[ObsSummary](_.attachmentIds)
  val maskNames          = Focus[ObsSummary](_.maskNames)
  val observingMode      = Focus[ObsSummary](_.observingMode)
  val observationTime    = Focus[ObsSummary](_.observationTime)
  val calibrationRole    = Focus[ObsSummary](_.calibrationRole)
  val posAngleConstraint = Focus[ObsSummary](_.posAngleConstraint)
  val obsReference       = Focus[ObsSummary](_.obsReference)

  private case class MaskWrapper(name: NonEmptyString)
  private object MaskWrapper:
    given Decoder[MaskWrapper] = deriveDecoder

  private case class AttachmentWrapper(id: Attachment.Id, mask: Option[MaskWrapper])
  private object AttachmentWrapper:
    given Decoder[AttachmentWrapper] = deriveDecoder

  // Only present, and not null, in a mode with the nod and shuffle option.
  private case class NodAndShuffleWrapper(nodAndShuffle: Option[Json])
  private object NodAndShuffleWrapper:
    given Decoder[NodAndShuffleWrapper] = deriveDecoder

  private case class NodAndShuffleModes(
    gmosNorthLongSlit: Option[NodAndShuffleWrapper],
    gmosSouthLongSlit: Option[NodAndShuffleWrapper]
  ):
    def isNodAndShuffle: Boolean =
      List(gmosNorthLongSlit, gmosSouthLongSlit).flatten.exists(_.nodAndShuffle.isDefined)
  private object NodAndShuffleModes:
    given Decoder[NodAndShuffleModes] = deriveDecoder

  given Decoder[ObsSummary] = Decoder.instance: c =>
    for
      id                 <- c.get[Observation.Id]("id")
      programId          <- c.downField("program").get[Program.Id]("id")
      title              <- c.get[String]("title")
      subtitle           <- c.get[Option[NonEmptyString]]("subtitle")
      instrument         <- c.get[Option[Instrument]]("instrument")
      constraints        <- c.get[ConstraintSet]("constraintSet")
      attachments        <- c.get[List[AttachmentWrapper]]("attachments")
      observingMode      <- c.get[Option[BasicConfiguration]]("observingMode")
      isNodAndShuffle    <- c.get[Option[NodAndShuffleModes]]("nodAndShuffleMode")
      observationTime    <- c.get[Option[Timestamp]]("observationTime")
      calibrationRole    <- c.get[Option[CalibrationRole]]("calibrationRole")
      posAngleConstraint <- c.get[PosAngleConstraint]("posAngleConstraint")
      obsReference       <-
        c.get[Option[HCursor]]("reference")
          .map(_.map(_.get[Option[ObservationReference]]("label")).sequence.map(_.flatten))
          .sequence
          .flatten
      workflowState      <-
        c.downField("workflow").downField("value").get[ObservationWorkflowState]("state")
    yield ObsSummary(
      id,
      programId,
      title,
      subtitle,
      instrument.getOrElse(Instrument.VisitorSouth),
      constraints,
      SortedSet.from(attachments.map(_.id)),
      SortedMap.from(attachments.collect { case AttachmentWrapper(id, Some(MaskWrapper(name))) =>
        id -> name
      }),
      observingMode,
      isNodAndShuffle.exists(_.isNodAndShuffle),
      observationTime.map(_.toInstant),
      calibrationRole,
      posAngleConstraint,
      obsReference,
      workflowState
    )
