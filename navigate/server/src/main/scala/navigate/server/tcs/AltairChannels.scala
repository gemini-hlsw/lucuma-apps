// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package navigate.server.tcs

import cats.effect.Resource
import eu.timepit.refined.types.string.NonEmptyString
import navigate.epics.Channel
import navigate.epics.EpicsService
import navigate.epics.EpicsSystem.TelltaleChannel
import navigate.epics.given
import navigate.server.acm.CadDirective
import navigate.server.acm.CarState

/**
 * Channels of the Altair control system. `useLwfs` and `wfsInit` are taskControl records, the ND
 * filters are assemblyControl records, and the beam splitter selection is a CAD record, all with
 * their parameters. The others are statuses, including the state and message of `prepareCm`, a
 * taskControl record that the TCS triggers.
 */
case class AltairChannels[F[_]](
  telltale:          TelltaleChannel[F],
  useLwfsParam:      Channel[F, String],
  wfsInitParam:      Channel[F, String],
  beamSplitterParam: Channel[F, String],
  beamSplitterDir:   Channel[F, CadDirective],
  calSourceDemand:   Channel[F, String],
  calSourceMode:     Channel[F, String],
  calSourceDir:      Channel[F, CadDirective],
  dmVoltDir:         Channel[F, CadDirective],
  ngsNdFilterParams: AltairChannels.NdFilterParamChannels[F],
  lgsNdFilterParams: AltairChannels.NdFilterParamChannels[F],
  useLwfs:           Channel[F, String],
  uStage:            Channel[F, String],
  zoomMode:          Channel[F, String],
  zoomBusy:          Channel[F, String],
  zoomInPosition:    Channel[F, Int],
  wfsPositionBusy:   Channel[F, CarState],
  gaosBusy:          Channel[F, CarState],
  matrixPrepState:   Channel[F, CarState],
  matrixPrepMessage: Channel[F, String],
  flattenBusy:       Channel[F, CarState],
  aoLoopRunning:     Channel[F, Int],
  aoLoopSettled:     Channel[F, Double],
  strapGate:         Channel[F, Int],
  sfoObserving:      Channel[F, Int],
  strapLoop:         Channel[F, Int],
  sfoLoop:           Channel[F, String],
  oiBlend:           Channel[F, Int],
  lgsP1Source:       Channel[F, Int],
  lgsOiSource:       Channel[F, Int],
  follow:            Channel[F, String],
  parked:            Channel[F, Int]
)

object AltairChannels {
  val sysName: String = "ALTAIR"

  // Names of the taskControl records, relative to the Altair top
  val UseLwfsRecord: String = "useLwfs"
  val WfsInitRecord: String = "wfcs:wfsInit"

  // Name of the beam splitter CAD record, relative to the Altair top
  val BeamSplitterRecord: String = "selectBs"

  // Name of the calibration source CAD record, relative to the Altair top
  val CalSourceRecord: String = "selectCalMode"

  // Name of the deformable mirror voltage CAD record, relative to the Altair top
  val DmVoltRecord: String = "dmVolt"

  // Names of the ND filter assemblyControl records, relative to the Altair top
  val NgsNdFilterRecord: String = "cc:ngsNDfiltAssembly"
  val LgsNdFilterRecord: String = "cc:lgsNDfiltAssembly"

  case class NdFilterParamChannels[F[_]](
    position: Channel[F, String],
    mode:     Channel[F, String]
  )

  object NdFilterParamChannels {
    def build[F[_]](
      service: EpicsService[F],
      top:     NonEmptyString,
      record:  String
    ): Resource[F, NdFilterParamChannels[F]] = for {
      p <- service.getChannel[String](top, s"$record.A")
      m <- service.getChannel[String](top, s"$record.MODE")
    } yield NdFilterParamChannels(p, m)
  }

  def build[F[_]](
    service: EpicsService[F],
    top:     NonEmptyString,
    sfoTop:  NonEmptyString
  ): Resource[F, AltairChannels[F]] = for {
    t   <- service.getChannel[String](top, "health.VAL").map(TelltaleChannel(sysName, _))
    ulp <- service.getChannel[String](top, s"$UseLwfsRecord.A")
    wip <- service.getChannel[String](top, s"$WfsInitRecord.A")
    bsp <- service.getChannel[String](top, s"$BeamSplitterRecord.A")
    bsd <- service.getChannel[CadDirective](top, s"$BeamSplitterRecord.DIR")
    csa <- service.getChannel[String](top, s"$CalSourceRecord.A")
    csm <- service.getChannel[String](top, s"$CalSourceRecord.MODE")
    csd <- service.getChannel[CadDirective](top, s"$CalSourceRecord.DIR")
    dmd <- service.getChannel[CadDirective](top, s"$DmVoltRecord.DIR")
    ngs <- NdFilterParamChannels.build(service, top, NgsNdFilterRecord)
    lgs <- NdFilterParamChannels.build(service, top, LgsNdFilterRecord)
    ul  <- service.getChannel[String](top, s"$UseLwfsRecord.VALA")
    us  <- service.getChannel[String](top, "cc:lgsustAssembly.VALA")
    zm  <- service.getChannel[String](top, "cc:lgszoomAssembly.MODE")
    zb  <- service.getChannel[String](top, "cc:lgszoomAssembly.BUSY")
    zp  <- service.getChannel[Int](top, "cc:lgszoomPosition.VALA")
    wpb <- service.getChannel[CarState](top, "cc:wfsposAssembly.BUSY")
    gb  <- service.getChannel[CarState](top, "WfcsCcC.VAL")
    mps <- service.getChannel[CarState](top, "prepareCm.BUSY")
    mpm <- service.getChannel[String](top, "prepareCm.MESS")
    fb  <- service.getChannel[CarState](top, "flatten.BUSY")
    lr  <- service.getChannel[Int](top, "wfcs:aoLoopRunning")
    ls  <- service.getChannel[Double](top, "wfcs:settled")
    sg  <- service.getChannel[Int](top, "strapDevStatus.VALH")
    so  <- service.getChannel[Int](sfoTop, "observing")
    sl  <- service.getChannel[Int](top, "wfcs:strapCorrCtl.VALA")
    fl2 <- service.getChannel[String](top, "cc:lgszoomSfoLoop.VAL")
    ob  <- service.getChannel[Int](top, "oiwfsSource.VALA")
    l1  <- service.getChannel[Int](top, "lgsttSource.VALA")
    lo  <- service.getChannel[Int](top, "lgsttSource.VALB")
    fl  <- service.getChannel[String](top, "followS.VAL")
    pk  <- service.getChannel[Int](top, "sad:parked.VAL")
  } yield AltairChannels(t,
                         ulp,
                         wip,
                         bsp,
                         bsd,
                         csa,
                         csm,
                         csd,
                         dmd,
                         ngs,
                         lgs,
                         ul,
                         us,
                         zm,
                         zb,
                         zp,
                         wpb,
                         gb,
                         mps,
                         mpm,
                         fb,
                         lr,
                         ls,
                         sg,
                         so,
                         sl,
                         fl2,
                         ob,
                         l1,
                         lo,
                         fl,
                         pk
  )
}
