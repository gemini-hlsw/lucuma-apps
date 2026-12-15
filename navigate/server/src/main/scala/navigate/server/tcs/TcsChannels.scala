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
import navigate.server.epicsdata.BinaryOnOff
import navigate.server.epicsdata.BinaryOnOffCapitalized
import navigate.server.epicsdata.BinaryYesNo
import navigate.server.epicsdata.DirSuffix

import TcsChannels.*

/**
 * All TCS channels, organized in groups. The members of each group are exported, so channels can be
 * accessed directly.
 */
case class TcsChannels[F[_]](
  telltale:   TelltaleChannel[F],
  mount:      MountChannels[F],
  targets:    TargetsChannels[F],
  probes:     GuideProbesChannels[F],
  guiding:    GuidingChannels[F],
  offsets:    OffsetsChannels[F],
  mechanisms: MechanismsChannels[F],
  ao:         AoChannels[F]
) {
  export mount.*
  export targets.*
  export probes.*
  export guiding.*
  export offsets.*
  export mechanisms.*
  export ao.*
}

object TcsChannels {

  private val sysName: String = "TCS"

  // Next case classes are the channel groups
  case class M1GuideConfigChannels[F[_]](
    weighting: Channel[F, String],
    source:    Channel[F, String],
    frames:    Channel[F, String],
    filename:  Channel[F, String]
  )

  object M1GuideConfigChannels {
    def build[F[_]](
      service: EpicsService[F],
      top:     TcsTop
    ): Resource[F, M1GuideConfigChannels[F]] = for {
      w <- service.getChannel[String](top.value, "m1GuideConfig.A")
      s <- service.getChannel[String](top.value, "m1GuideConfig.B")
      f <- service.getChannel[String](top.value, "m1GuideConfig.C")
      n <- service.getChannel[String](top.value, "m1GuideConfig.D")
    } yield M1GuideConfigChannels(w, s, f, n)
  }

  case class M2GuideConfigChannels[F[_]](
    source:     Channel[F, String],
    samplefreq: Channel[F, String],
    filter:     Channel[F, String],
    freq1:      Channel[F, String],
    freq2:      Channel[F, String],
    beam:       Channel[F, String],
    reset:      Channel[F, String]
  )

  object M2GuideConfigChannels {
    def build[F[_]](
      service: EpicsService[F],
      top:     TcsTop
    ): Resource[F, M2GuideConfigChannels[F]] = for {
      sr <- service.getChannel[String](top.value, "m2GuideConfig.A")
      sf <- service.getChannel[String](top.value, "m2GuideConfig.B")
      fl <- service.getChannel[String](top.value, "m2GuideConfig.C")
      f1 <- service.getChannel[String](top.value, "m2GuideConfig.D")
      f2 <- service.getChannel[String](top.value, "m2GuideConfig.E")
      bm <- service.getChannel[String](top.value, "m2GuideConfig.F")
      rs <- service.getChannel[String](top.value, "m2GuideConfig.G")
    } yield M2GuideConfigChannels(sr, sf, fl, f1, f2, bm, rs)
  }

  case class MountGuideChannels[F[_]](
    mode:     Channel[F, String],
    source:   Channel[F, String],
    p1weight: Channel[F, String],
    p2weight: Channel[F, String]
  )

  object MountGuideChannels {
    def build[F[_]](
      service: EpicsService[F],
      top:     TcsTop
    ): Resource[F, MountGuideChannels[F]] = for {
      mn <- service.getChannel[String](top.value, "mountGuideMode.A")
      sr <- service.getChannel[String](top.value, "mountGuideMode.B")
      p1 <- service.getChannel[String](top.value, "mountGuideMode.C")
      p2 <- service.getChannel[String](top.value, "mountGuideMode.D")
    } yield MountGuideChannels(mn, sr, p1, p2)
  }

  case class OiwfsSelectChannels[F[_]](
    oiName: Channel[F, String],
    output: Channel[F, String]
  )

  object OiwfsSelectChannels {
    def build[F[_]](
      service: EpicsService[F],
      top:     TcsTop
    ): Resource[F, OiwfsSelectChannels[F]] = for {
      oi  <- service.getChannel[String](top.value, "oiwfsSelect.A")
      out <- service.getChannel[String](top.value, "oiwfsSelect.B")
    } yield OiwfsSelectChannels(oi, out)
  }

  case class EnclosureChannels[F[_]](
    ecsDomeMode:      Channel[F, String],
    ecsShutterMode:   Channel[F, String],
    ecsSlitHeight:    Channel[F, String],
    ecsDomeEnable:    Channel[F, String],
    ecsShutterEnable: Channel[F, String],
    ecsMoveAngle:     Channel[F, String],
    ecsShutterTop:    Channel[F, String],
    ecsShutterBottom: Channel[F, String],
    ecsVentGateEast:  Channel[F, String],
    ecsVentGateWest:  Channel[F, String]
  )

  object EnclosureChannels {
    def build[F[_]](
      service: EpicsService[F],
      top:     TcsTop
    ): Resource[F, EnclosureChannels[F]] =
      for {
        edm <- service.getChannel[String](top.value, "carouselMode.A")
        esm <- service.getChannel[String](top.value, "carouselMode.B")
        esh <- service.getChannel[String](top.value, "carouselMode.C")
        ede <- service.getChannel[String](top.value, "carouselMode.D")
        ese <- service.getChannel[String](top.value, "carouselMode.E")
        ema <- service.getChannel[String](top.value, "carousel.A")
        est <- service.getChannel[String](top.value, "shutter.A")
        esb <- service.getChannel[String](top.value, "shutter.B")
        eve <- service.getChannel[String](top.value, "ventgates.A")
        evw <- service.getChannel[String](top.value, "ventgates.B")
      } yield EnclosureChannels(
        edm,
        esm,
        esh,
        ede,
        ese,
        ema,
        est,
        esb,
        eve,
        evw
      )
  }

  case class M1Channels[F[_]](
    telltale:        TelltaleChannel[F],
    park:            Channel[F, String],
    figUpdates:      Channel[F, String],
    zero:            Channel[F, String],
    loadModelFile:   Channel[F, String],
    saveModelFile:   Channel[F, String],
    aoEnable:        Channel[F, BinaryOnOffCapitalized],
    savedModelName:  Channel[F, String],
    savedModelValid: Channel[F, String]
  )

  object M1Channels {
    def build[F[_]](
      service: EpicsService[F],
      tcsTop:  TcsTop,
      m1Top:   M1Top
    ): Resource[F, M1Channels[F]] = for {
      tt  <- service.getChannel[String](m1Top.value, "health.VAL").map(TelltaleChannel("M1", _))
      prk <- service.getChannel[String](tcsTop.value, "m1Park.A")
      fup <- service.getChannel[String](tcsTop.value, "m1FigUpdates.A")
      zr  <- service.getChannel[String](tcsTop.value, "m1ZeroSet.A")
      ld  <- service.getChannel[String](tcsTop.value, "m1ModelRestore.A")
      sv  <- service.getChannel[String](tcsTop.value, "m1ModelSave.A")
      ao  <- service.getChannel[BinaryOnOffCapitalized](m1Top.value, "aosOn.VAL")
      mn  <- service.getChannel[String](tcsTop.value, "drives:m1ModelName.VAL")
      mv  <- service.getChannel[String](tcsTop.value, "drives:m1ModelValid.VAL")
    } yield M1Channels(
      tt,
      prk,
      fup,
      zr,
      ld,
      sv,
      ao,
      mn,
      mv
    )
  }

  case class TargetChannels[F[_]](
    objectName:     Channel[F, String],
    coordSystem:    Channel[F, String],
    coord1:         Channel[F, String],
    coord2:         Channel[F, String],
    epoch:          Channel[F, String],
    equinox:        Channel[F, String],
    parallax:       Channel[F, String],
    properMotion1:  Channel[F, String],
    properMotion2:  Channel[F, String],
    radialVelocity: Channel[F, String],
    brightness:     Channel[F, String],
    ephemerisFile:  Channel[F, String]
  )

  case class ProbeTrackingChannels[F[_]](
    nodachopa: Channel[F, String],
    nodachopb: Channel[F, String],
    nodbchopa: Channel[F, String],
    nodbchopb: Channel[F, String]
  )

  case class ProbeTrackingStateChannels[F[_]](
    nodachopa: Channel[F, String],
    nodachopb: Channel[F, String],
    nodbchopa: Channel[F, String],
    nodbchopb: Channel[F, String]
  )

  case class SlewChannels[F[_]](
    zeroChopThrow:            Channel[F, String],
    zeroSourceOffset:         Channel[F, String],
    zeroSourceDiffTrack:      Channel[F, String],
    zeroMountOffset:          Channel[F, String],
    zeroMountDiffTrack:       Channel[F, String],
    shortcircuitTargetFilter: Channel[F, String],
    shortcircuitMountFilter:  Channel[F, String],
    resetPointing:            Channel[F, String],
    stopGuide:                Channel[F, String],
    zeroGuideOffset:          Channel[F, String],
    zeroInstrumentOffset:     Channel[F, String],
    autoparkPwfs1:            Channel[F, String],
    autoparkPwfs2:            Channel[F, String],
    autoparkOiwfs:            Channel[F, String],
    autoparkGems:             Channel[F, String],
    autoparkAowfs:            Channel[F, String]
  )

  case class RotatorChannels[F[_]](
    ipa:     Channel[F, String],
    system:  Channel[F, String],
    equinox: Channel[F, String],
    iaa:     Channel[F, String]
  )

  case class OriginChannels[F[_]](
    xa: Channel[F, String],
    ya: Channel[F, String],
    xb: Channel[F, String],
    yb: Channel[F, String],
    xc: Channel[F, String],
    yc: Channel[F, String]
  )

  case class ProbeChannels[F[_]](
    parkDir: Channel[F, CadDirective],
    follow:  Channel[F, String]
  )

  case class AgMechChannels[F[_]](
    parkDir:  Channel[F, CadDirective],
    position: Channel[F, String]
  )

  object AgMechChannels {
    def build[F[_]](
      service: EpicsService[F],
      prefix:  String
    ): Resource[F, AgMechChannels[F]] =
      for {
        prk <- service.getChannel[CadDirective](s"${prefix}Park$DirSuffix")
        pos <- service.getChannel[String](s"${prefix}.A")
      } yield AgMechChannels(prk, pos)
  }

  case class PwfsMechCmdChannels[F[_]](
    filter:    Channel[F, String],
    fieldStop: Channel[F, String]
  )

  object PwfsMechCmdChannels {
    def build[F[_]](
      service: EpicsService[F],
      top:     TcsTop,
      name:    String
    ): Resource[F, PwfsMechCmdChannels[F]] =
      for {
        flt <- service.getChannel[String](top.value, s"${name}Filter.A")
        fds <- service.getChannel[String](top.value, s"${name}Fldstop.A")
      } yield PwfsMechCmdChannels(flt, fds)
  }

  case class ChopConfigChannels[F[_]](
    typ:       Channel[F, String],
    source:    Channel[F, String],
    frequency: Channel[F, String],
    dutyCycle: Channel[F, String]
  )

  object ChopConfigChannels {
    def build[F[_]](
      service: EpicsService[F],
      top:     TcsTop
    ): Resource[F, ChopConfigChannels[F]] =
      for {
        tp  <- service.getChannel[String](top.value, "chopConfig.A")
        src <- service.getChannel[String](top.value, "chopConfig.B")
        fr  <- service.getChannel[String](top.value, "chopConfig.C")
        dc  <- service.getChannel[String](top.value, "chopConfig.D")
      } yield ChopConfigChannels(tp, src, fr, dc)
  }

  case class ChopRelativeChannels[F[_]](
    thrw:    Channel[F, String],
    angle:   Channel[F, String],
    system:  Channel[F, String],
    equinox: Channel[F, String]
  )

  object ChopRelativeChannels {
    def build[F[_]](
      service: EpicsService[F],
      top:     TcsTop
    ): Resource[F, ChopRelativeChannels[F]] =
      for {
        tr  <- service.getChannel[String](top.value, "chopRelative.A")
        an  <- service.getChannel[String](top.value, "chopRelative.B")
        sys <- service.getChannel[String](top.value, "chopRelative.C")
        eq  <- service.getChannel[String](top.value, "chopRelative.D")
      } yield ChopRelativeChannels(tr, an, sys, eq)
  }

  def buildTargetChannels[F[_]](
    service: EpicsService[F],
    prefix:  String
  ): Resource[F, TargetChannels[F]] =
    for {
      on  <- service.getChannel[String](prefix + ".A")
      cs  <- service.getChannel[String](prefix + ".B")
      co1 <- service.getChannel[String](prefix + ".C")
      co2 <- service.getChannel[String](prefix + ".D")
      eq  <- service.getChannel[String](prefix + ".E")
      ep  <- service.getChannel[String](prefix + ".F")
      pr  <- service.getChannel[String](prefix + ".G")
      pm1 <- service.getChannel[String](prefix + ".H")
      pm2 <- service.getChannel[String](prefix + ".I")
      rv  <- service.getChannel[String](prefix + ".J")
      br  <- service.getChannel[String](prefix + ".K")
      eph <- service.getChannel[String](prefix + ".L")
    } yield TargetChannels(
      on,
      cs,
      co1,
      co2,
      ep,
      eq,
      pr,
      pm1,
      pm2,
      rv,
      br,
      eph
    )

  def buildProbeTrackingChannels[F[_]](
    service: EpicsService[F],
    top:     TcsTop,
    name:    String
  ): Resource[F, ProbeTrackingChannels[F]] = for {
    aa <- service.getChannel[String](top.value, s"config$name.A")
    ab <- service.getChannel[String](top.value, s"config$name.B")
    ba <- service.getChannel[String](top.value, s"config$name.D")
    bb <- service.getChannel[String](top.value, s"config$name.E")
  } yield ProbeTrackingChannels(aa, ab, ba, bb)

  def buildProbeTrackingStateChannels[F[_]](
    service: EpicsService[F],
    top:     TcsTop,
    name:    String
  ): Resource[F, ProbeTrackingStateChannels[F]] = for {
    aa <- service.getChannel[String](top.value, s"config$name.VALA")
    ab <- service.getChannel[String](top.value, s"config$name.VALB")
    ba <- service.getChannel[String](top.value, s"config$name.VALD")
    bb <- service.getChannel[String](top.value, s"config$name.VALE")
  } yield ProbeTrackingStateChannels(aa, ab, ba, bb)

  def buildSlewChannels[F[_]](
    service: EpicsService[F],
    top:     TcsTop
  ): Resource[F, SlewChannels[F]] = for {
    zct <- service.getChannel[String](top.value, "slew.A")
    zso <- service.getChannel[String](top.value, "slew.B")
    zsd <- service.getChannel[String](top.value, "slew.C")
    zmo <- service.getChannel[String](top.value, "slew.D")
    zmd <- service.getChannel[String](top.value, "slew.E")
    fl1 <- service.getChannel[String](top.value, "slew.F")
    fl2 <- service.getChannel[String](top.value, "slew.G")
    rp  <- service.getChannel[String](top.value, "slew.H")
    sg  <- service.getChannel[String](top.value, "slew.I")
    zgo <- service.getChannel[String](top.value, "slew.J")
    zio <- service.getChannel[String](top.value, "slew.K")
    ap1 <- service.getChannel[String](top.value, "slew.L")
    ap2 <- service.getChannel[String](top.value, "slew.M")
    aoi <- service.getChannel[String](top.value, "slew.N")
    agm <- service.getChannel[String](top.value, "slew.O")
    aao <- service.getChannel[String](top.value, "slew.P")
  } yield SlewChannels(
    zct,
    zso,
    zsd,
    zmo,
    zmd,
    fl1,
    fl2,
    rp,
    sg,
    zgo,
    zio,
    ap1,
    ap2,
    aoi,
    agm,
    aao
  )

  def buildRotatorChannels[F[_]](
    service: EpicsService[F],
    top:     TcsTop
  ): Resource[F, RotatorChannels[F]] = for {
    ipa     <- service.getChannel[String](top.value, "rotator.A")
    system  <- service.getChannel[String](top.value, "rotator.B")
    equinox <- service.getChannel[String](top.value, "rotator.C")
    iaa     <- service.getChannel[String](top.value, "rotator.D")
  } yield RotatorChannels(
    ipa,
    system,
    equinox,
    iaa
  )

  def buildOriginChannels[F[_]](
    service: EpicsService[F],
    top:     TcsTop
  ): Resource[F, OriginChannels[F]] = for {
    xa <- service.getChannel[String](top.value, "poriginA.A")
    ya <- service.getChannel[String](top.value, "poriginA.B")
    xb <- service.getChannel[String](top.value, "poriginB.A")
    yb <- service.getChannel[String](top.value, "poriginB.B")
    xc <- service.getChannel[String](top.value, "poriginC.A")
    yc <- service.getChannel[String](top.value, "poriginC.B")
  } yield OriginChannels(
    xa,
    ya,
    xb,
    yb,
    xc,
    yc
  )

  def buildProbeChannels[F[_]](
    service: EpicsService[F],
    prefix:  String
  ): Resource[F, ProbeChannels[F]] = for {
    pd <- service.getChannel[CadDirective](s"${prefix}Park${DirSuffix}")
    fl <- service.getChannel[String](s"${prefix}Follow.A")
  } yield ProbeChannels(pd, fl)

  case class WfsObserveChannels[F[_]](
    numberOfExposures: Channel[F, String],
    interval:          Channel[F, String],
    options:           Channel[F, String],
    label:             Channel[F, String],
    output:            Channel[F, String],
    path:              Channel[F, String],
    fileName:          Channel[F, String]
  )

  object WfsObserveChannels {
    def build[F[_]](
      service: EpicsService[F],
      top:     TcsTop,
      wfs:     String
    ): Resource[F, WfsObserveChannels[F]] = for {
      ne <- service.getChannel[String](top.value, s"${wfs}Observe.A")
      in <- service.getChannel[String](top.value, s"${wfs}Observe.B")
      op <- service.getChannel[String](top.value, s"${wfs}Observe.C")
      lb <- service.getChannel[String](top.value, s"${wfs}Observe.D")
      ou <- service.getChannel[String](top.value, s"${wfs}Observe.E")
      pa <- service.getChannel[String](top.value, s"${wfs}Observe.F")
      fn <- service.getChannel[String](top.value, s"${wfs}Observe.G")
    } yield WfsObserveChannels(
      ne,
      in,
      op,
      lb,
      ou,
      pa,
      fn
    )
  }

  case class WfsClosedLoopChannels[F[_]](
    global:      Channel[F, String],
    average:     Channel[F, String],
    zernikes2m2: Channel[F, String],
    mult:        Channel[F, String]
  )

  object WfsClosedLoopChannels {
    def build[F[_]](
      service: EpicsService[F],
      top:     TcsTop,
      wfs:     String
    ): Resource[F, WfsClosedLoopChannels[F]] = for {
      gl <- service.getChannel[String](top.value, s"${wfs}Seq.A")
      av <- service.getChannel[String](top.value, s"${wfs}Seq.B")
      z2 <- service.getChannel[String](top.value, s"${wfs}Seq.C")
      m  <- service.getChannel[String](top.value, s"${wfs}Seq.D")
    } yield WfsClosedLoopChannels(gl, av, z2, m)
  }

  case class WfsChannels[F[_]](
    observe:    WfsObserveChannels[F],
    stop:       Channel[F, CadDirective],
    procParams: Channel[F, String],
    dark:       Channel[F, String],
    closedLoop: WfsClosedLoopChannels[F]
  )

  object WfsChannels {
    def build[F[_]](
      service: EpicsService[F],
      top:     TcsTop,
      wfsl:    String,
      wfss:    String
    ): Resource[F, WfsChannels[F]] = for {
      ob <- WfsObserveChannels.build(service, top, wfsl)
      st <- service.getChannel[CadDirective](top.value, s"${wfsl}StopObserve${DirSuffix}")
      pr <- service.getChannel[String](top.value, s"${wfss}detSigInit.A")
      dk <- service.getChannel[String](top.value, s"${wfss}SeqDark.A")
      cl <- WfsClosedLoopChannels.build(service, top, wfss)
    } yield WfsChannels(ob, st, pr, dk, cl)
  }

  case class GuideConfigStatusChannels[F[_]](
    pwfs1Integrating:  Channel[F, BinaryYesNo],
    pwfs2Integrating:  Channel[F, BinaryYesNo],
    oiwfsIntegrating:  Channel[F, BinaryYesNo],
    m2State:           Channel[F, BinaryOnOff],
    absorbTipTilt:     Channel[F, Int],
    m2ComaCorrection:  Channel[F, BinaryOnOff],
    m1State:           Channel[F, BinaryOnOff],
    m1Source:          Channel[F, String],
    p1ProbeGuide:      Channel[F, Double],
    p2ProbeGuide:      Channel[F, Double],
    oiProbeGuide:      Channel[F, Double],
    p1ProbeGuided:     Channel[F, Double],
    p2ProbeGuided:     Channel[F, Double],
    oiProbeGuided:     Channel[F, Double],
    mountP1Weight:     Channel[F, Double],
    mountP2Weight:     Channel[F, Double],
    m2P1Guide:         Channel[F, String],
    m2P2Guide:         Channel[F, String],
    m2OiGuide:         Channel[F, String],
    m2AoGuide:         Channel[F, String],
    probeGuideEnabled: Channel[F, String],
    probeGuideSource:  Channel[F, String],
    probeGuideSink:    Channel[F, String]
  )

  object GuideConfigStatusChannels {
    def build[F[_]](
      service: EpicsService[F],
      top:     TcsTop
    ): Resource[F, GuideConfigStatusChannels[F]] = for {
      p1i   <- service.getChannel[BinaryYesNo](top.value, "drives:p1Integrating.VAL")
      p2i   <- service.getChannel[BinaryYesNo](top.value, "drives:p2Integrating.VAL")
      oii   <- service.getChannel[BinaryYesNo](top.value, "drives:oiIntegrating.VAL")
      m2    <- service.getChannel[BinaryOnOff](top.value, "om:m2GuideState.VAL")
      tt    <- service.getChannel[Int](top.value, "absorbTipTiltFlag.VAL")
      cm    <- service.getChannel[BinaryOnOff](top.value, "im:m2gm:comaCorrectFlag.VAL")
      m1    <- service.getChannel[BinaryOnOff](top.value, "im:m1GuideOn.VAL")
      m1s   <- service.getChannel[String](top.value, "m1GuideConfig.VALB")
      p1pg  <- service.getChannel[Double](top.value, "ak:wfsguide:p1weight.VAL")
      p2pg  <- service.getChannel[Double](top.value, "ak:wfsguide:p2weight.VAL")
      oipg  <- service.getChannel[Double](top.value, "ak:wfsguide:oiweight.VAL")
      p1pd  <- service.getChannel[Double](top.value, "wfsGuideMode:p1.VAL")
      p2pd  <- service.getChannel[Double](top.value, "wfsGuideMode:p2.VAL")
      oipd  <- service.getChannel[Double](top.value, "wfsGuideMode:oi.VAL")
      p1w   <- service.getChannel[Double](top.value, "mountGuideMode.VALC")
      p2w   <- service.getChannel[Double](top.value, "mountGuideMode.VALD")
      m2p1g <- service.getChannel[String](top.value, "drives:p1GuideConfig.VAL")
      m2p2g <- service.getChannel[String](top.value, "drives:p2GuideConfig.VAL")
      m2oig <- service.getChannel[String](top.value, "drives:oiGuideConfig.VAL")
      m2aog <- service.getChannel[String](top.value, "drives:aoGuideConfig.VAL")
      pgon  <- service.getChannel[String](top.value, "wfsGuideMode.VALA")
      pgsrc <- service.getChannel[String](top.value, "wfsGuideMode.VALB")
      pgsnk <- service.getChannel[String](top.value, "wfsGuideMode.VALH")
    } yield GuideConfigStatusChannels(
      p1i,
      p2i,
      oii,
      m2,
      tt,
      cm,
      m1,
      m1s,
      p1pg,
      p2pg,
      oipg,
      p1pd,
      p2pd,
      oipd,
      p1w,
      p2w,
      m2p1g,
      m2p2g,
      m2oig,
      m2aog,
      pgon,
      pgsrc,
      pgsnk
    )
  }

  case class ProbeGuideModeChannels[F[_]](
    state: Channel[F, String],
    from:  Channel[F, String],
    to:    Channel[F, String]
  )

  object ProbeGuideModeChannels {
    def build[F[_]](
      service: EpicsService[F],
      top:     TcsTop
    ): Resource[F, ProbeGuideModeChannels[F]] = for {
      state <- service.getChannel[String](top.value, "wfsGuideMode.A")
      from  <- service.getChannel[String](top.value, "wfsGuideMode.B")
      to    <- service.getChannel[String](top.value, "wfsGuideMode.C")
    } yield ProbeGuideModeChannels(state, from, to)
  }

  case class M2BafflesChannels[F[_]](
    deployBaffle:  Channel[F, String],
    centralBaffle: Channel[F, String]
  )

  object M2BafflesChannels {
    def build[F[_]](
      service: EpicsService[F],
      top:     TcsTop
    ): Resource[F, M2BafflesChannels[F]] = for {
      dpl <- service.getChannel[String](top.value, "m2Baffle.A")
      cnt <- service.getChannel[String](top.value, "m2Baffle.B")
    } yield M2BafflesChannels(dpl, cnt)
  }

  case class AdjustChannels[F[_]](
    frame:  Channel[F, String],
    size:   Channel[F, String],
    angle:  Channel[F, String],
    vtMask: Channel[F, String]
  )

  object AdjustChannels {
    def build[F[_]](
      service: EpicsService[F],
      top:     TcsTop,
      name:    String
    ): Resource[F, AdjustChannels[F]] = for {
      frm <- service.getChannel[String](top.value, s"${name}Adjust.A")
      sz  <- service.getChannel[String](top.value, s"${name}Adjust.B")
      an  <- service.getChannel[String](top.value, s"${name}Adjust.C")
      vt  <- service.getChannel[String](top.value, s"${name}Adjust.D")
    } yield AdjustChannels(frm, sz, an, vt)
  }

  case class PointingModelAdjustChannels[F[_]](
    frame: Channel[F, String],
    size:  Channel[F, String],
    angle: Channel[F, String]
  )

  object PointingModelAdjustChannels {
    def build[F[_]](
      service: EpicsService[F],
      top:     TcsTop,
      cadName: String
    ): Resource[F, PointingModelAdjustChannels[F]] = for {
      frm <- service.getChannel[String](top.value, s"$cadName.A")
      sze <- service.getChannel[String](top.value, s"$cadName.B")
      ang <- service.getChannel[String](top.value, s"$cadName.C")
    } yield PointingModelAdjustChannels[F](
      frm,
      sze,
      ang
    )
  }

  case class OffsetCommandChannels[F[_]](
    vt:    Channel[F, String],
    index: Channel[F, String]
  )

  object OffsetCommandChannels {
    def build[F[_]](
      service:   EpicsService[F],
      top:       TcsTop,
      cadPrefix: String
    ): Resource[F, OffsetCommandChannels[F]] = for {
      vt  <- service.getChannel[String](top.value, s"${cadPrefix}Offset.A")
      idx <- service.getChannel[String](top.value, s"${cadPrefix}Offset.B")
    } yield OffsetCommandChannels(vt, idx)
  }

  case class FocalPlaneOffsetCommandChannels[F[_]](
    x: Channel[F, String],
    y: Channel[F, String]
  )

  object FocalPlaneOffsetCommandChannels {
    def build[F[_]](
      service:   EpicsService[F],
      top:       TcsTop,
      cadPrefix: String
    ): Resource[F, FocalPlaneOffsetCommandChannels[F]] = for {
      x <- service.getChannel[String](top.value, s"$cadPrefix.A")
      y <- service.getChannel[String](top.value, s"$cadPrefix.B")
    } yield FocalPlaneOffsetCommandChannels(x, y)
  }

  case class TargetFilterChannels[F[_]](
    bandWidth:    Channel[F, String],
    maxVelocity:  Channel[F, String],
    grabRadius:   Channel[F, String],
    shortCircuit: Channel[F, String]
  )

  object TargetFilterChannels {
    def build[F[_]](
      service: EpicsService[F],
      top:     TcsTop
    ): Resource[F, TargetFilterChannels[F]] = for {
      bw <- service.getChannel[String](top.value, "filter1.A")
      mv <- service.getChannel[String](top.value, "filter1.B")
      gr <- service.getChannel[String](top.value, "filter1.C")
      sc <- service.getChannel[String](top.value, "filter1.D")
    } yield TargetFilterChannels(
      bw,
      mv,
      gr,
      sc
    )
  }

  case class PointingCorrections[F[_]](
    localCA: Channel[F, Double],
    localCE: Channel[F, Double],
    guideCA: Channel[F, Double],
    guideCE: Channel[F, Double]
  )

  object PointingCorrections {
    def build[F[_]](
      service: EpicsService[F],
      top:     TcsTop
    ): Resource[F, PointingCorrections[F]] = for {
      lca <- service.getChannel[Double](top.value, "sad:calocal.VAL")
      lce <- service.getChannel[Double](top.value, "sad:celocal.VAL")
      gca <- service.getChannel[Double](top.value, "sad:caguide.VAL")
      gce <- service.getChannel[Double](top.value, "sad:ceguide.VAL")
    } yield PointingCorrections(lca, lce, gca, gce)
  }

  case class PointingConfigChannels[F[_]](
    name:  Channel[F, String],
    level: Channel[F, String],
    value: Channel[F, String]
  )

  object PointingConfigChannels {
    def build[F[_]](
      service: EpicsService[F],
      top:     TcsTop
    ): Resource[F, PointingConfigChannels[F]] = for {
      nm <- service.getChannel[String](top.value, "pointParam.A")
      lv <- service.getChannel[String](top.value, "pointParam.B")
      vl <- service.getChannel[String](top.value, "pointParam.C")
    } yield PointingConfigChannels(nm, lv, vl)
  }

  case class EnclosureStateChannels[F[_]](
    domeMode:         Channel[F, String],
    shuttersMode:     Channel[F, String],
    shuttersAperture: Channel[F, String],
    domeEnabled:      Channel[F, Int],
    shuttersEnabled:  Channel[F, Int]
  )

  object EnclosureStateChannels {
    def build[F[_]](
      service: EpicsService[F],
      top:     TcsTop
    ): Resource[F, EnclosureStateChannels[F]] = for {
      dmod  <- service.getChannel[String](top.value, "carouselMode.VALA")
      shmod <- service.getChannel[String](top.value, "carouselMode.VALB")
      shap  <- service.getChannel[String](top.value, "carouselMode.VALC")
      dmen  <- service.getChannel[Int](top.value, "carouselMode.VALD")
      shen  <- service.getChannel[Int](top.value, "carouselMode.VALE")
    } yield EnclosureStateChannels(
      dmod,
      shmod,
      shap,
      dmen,
      shen
    )
  }

  /** Mount and rotator control and status. */
  case class MountChannels[F[_]](
    telescopeParkDir: Channel[F, CadDirective],
    mountFollow:      Channel[F, String],
    rotStopBrake:     Channel[F, String],
    rotParkDir:       Channel[F, CadDirective],
    rotFollow:        Channel[F, String],
    rotMoveAngle:     Channel[F, String],
    slew:             SlewChannels[F],
    rotator:          RotatorChannels[F],
    azimuthWrap:      Channel[F, String],
    rotatorWrap:      Channel[F, String],
    demandAzimuth:    Channel[F, Double],
    demandRotator:    Channel[F, Double],
    inPosition:       Channel[F, String],
    agInPosition:     Channel[F, Double],
    nodState:         Channel[F, String],
    programId:        Channel[F, String]
  )

  object MountChannels {
    def build[F[_]](
      service: EpicsService[F],
      tcsTop:  TcsTop
    ): Resource[F, MountChannels[F]] = for {
      tpd   <- service.getChannel[CadDirective](tcsTop.value, s"telpark$DirSuffix")
      mf    <- service.getChannel[String](tcsTop.value, "mcFollow.A")
      rsb   <- service.getChannel[String](tcsTop.value, "rotStop.B")
      rpd   <- service.getChannel[CadDirective](tcsTop.value, s"rotPark$DirSuffix")
      rf    <- service.getChannel[String](tcsTop.value, "crFollow.A")
      rma   <- service.getChannel[String](tcsTop.value, "rotMove.A")
      slw   <- buildSlewChannels(service, tcsTop)
      rot   <- buildRotatorChannels(service, tcsTop)
      nodS  <- service.getChannel[String](tcsTop.value, "sad:nodState.VAL")
      inpo  <- service.getChannel[String](tcsTop.value, "sad:inPosition.VAL")
      agip  <- service.getChannel[Double](tcsTop.value, "agInPosCalc.VAL")
      azwr  <- service.getChannel[String](tcsTop.value, "azwrap.A")
      rtwr  <- service.getChannel[String](tcsTop.value, "rotwrap.A")
      dmaz  <- service.getChannel[Double](tcsTop.value, "demandAz.VAL")
      dmrot <- service.getChannel[Double](tcsTop.value, "demandRma.VAL")
      pid   <- service.getChannel[String](tcsTop.value, "sad:programID.VAL")
    } yield MountChannels(
      telescopeParkDir = tpd,
      mountFollow = mf,
      rotStopBrake = rsb,
      rotParkDir = rpd,
      rotFollow = rf,
      rotMoveAngle = rma,
      slew = slw,
      rotator = rot,
      azimuthWrap = azwr,
      rotatorWrap = rtwr,
      demandAzimuth = dmaz,
      demandRotator = dmrot,
      inPosition = inpo,
      agInPosition = agip,
      nodState = nodS,
      programId = pid
    )
  }

  /** Targets, wavelengths and target readouts. */
  case class TargetsChannels[F[_]](
    sourceA:              TargetChannels[F],
    pwfs1Target:          TargetChannels[F],
    pwfs2Target:          TargetChannels[F],
    oiwfsTarget:          TargetChannels[F],
    wavelSourceA:         Channel[F, String],
    wavelSourceB:         Channel[F, String],
    wavelPwfs1:           Channel[F, String],
    wavelPwfs2:           Channel[F, String],
    wavelOiwfs:           Channel[F, String],
    sourceATargetReadout: Channel[F, Array[Double]],
    pwfs1TargetReadout:   Channel[F, Array[Double]],
    pwfs2TargetReadout:   Channel[F, Array[Double]],
    oiwfsTargetReadout:   Channel[F, Array[Double]],
    sourceAWavelength:    Channel[F, Double],
    targetFilter:         TargetFilterChannels[F]
  )

  object TargetsChannels {
    def build[F[_]](
      service: EpicsService[F],
      tcsTop:  TcsTop
    ): Resource[F, TargetsChannels[F]] = for {
      sra  <- buildTargetChannels(service, s"${tcsTop.value}sourceA")
      p1t  <- buildTargetChannels(service, s"${tcsTop.value}pwfs1")
      p2t  <- buildTargetChannels(service, s"${tcsTop.value}pwfs2")
      oit  <- buildTargetChannels(service, s"${tcsTop.value}oiwfs")
      wva  <- service.getChannel[String](tcsTop.value, "wavelSourceA.A")
      wvb  <- service.getChannel[String](tcsTop.value, "wavelSourceB.A")
      wvp1 <- service.getChannel[String](tcsTop.value, "wavelPwfs1.A")
      wvp2 <- service.getChannel[String](tcsTop.value, "wavelPwfs2.A")
      wvoi <- service.getChannel[String](tcsTop.value, "wavelOiwfs.A")
      tf   <- TargetFilterChannels.build(service, tcsTop)
      satr <- service.getChannel[Array[Double]](tcsTop.value, "sad:targetA.VAL")
      p1tr <- service.getChannel[Array[Double]](tcsTop.value, "sad:targetPwfs1.VAL")
      p2tr <- service.getChannel[Array[Double]](tcsTop.value, "sad:targetPwfs2.VAL")
      oitr <- service.getChannel[Array[Double]](tcsTop.value, "sad:targetOiwfs.VAL")
      swa  <- service.getChannel[Double](tcsTop.value, "sad:sourceAWavelength.VAL")
    } yield TargetsChannels(
      sourceA = sra,
      pwfs1Target = p1t,
      pwfs2Target = p2t,
      oiwfsTarget = oit,
      wavelSourceA = wva,
      wavelSourceB = wvb,
      wavelPwfs1 = wvp1,
      wavelPwfs2 = wvp2,
      wavelOiwfs = wvoi,
      sourceATargetReadout = satr,
      pwfs1TargetReadout = p1tr,
      pwfs2TargetReadout = p2tr,
      oiwfsTargetReadout = oitr,
      sourceAWavelength = swa,
      targetFilter = tf
    )
  }

  /** Guide probes and wavefront sensors. */
  case class GuideProbesChannels[F[_]](
    p1ProbeTracking:      ProbeTrackingChannels[F],
    p1Probe:              ProbeChannels[F],
    p2ProbeTracking:      ProbeTrackingChannels[F],
    p2Probe:              ProbeChannels[F],
    oiProbeTracking:      ProbeTrackingChannels[F],
    oiProbe:              ProbeChannels[F],
    pwfs1:                WfsChannels[F],
    pwfs2:                WfsChannels[F],
    oiwfs:                WfsChannels[F],
    probeGuideMode:       ProbeGuideModeChannels[F],
    oiwfsSelect:          OiwfsSelectChannels[F],
    p1ProbeTrackingState: ProbeTrackingStateChannels[F],
    p2ProbeTrackingState: ProbeTrackingStateChannels[F],
    oiProbeTrackingState: ProbeTrackingStateChannels[F],
    pwfs1Mechs:           PwfsMechCmdChannels[F],
    pwfs2Mechs:           PwfsMechCmdChannels[F],
    pwfs1UnwrapDir:       Channel[F, CadDirective],
    pwfs2UnwrapDir:       Channel[F, CadDirective]
  )

  object GuideProbesChannels {
    def build[F[_]](
      service: EpicsService[F],
      tcsTop:  TcsTop
    ): Resource[F, GuideProbesChannels[F]] = for {
      p1g  <- buildProbeTrackingChannels(service, tcsTop, "Pwfs1")
      p1p  <- buildProbeChannels(service, s"${tcsTop.value.value}pwfs1")
      p2g  <- buildProbeTrackingChannels(service, tcsTop, "Pwfs2")
      p2p  <- buildProbeChannels(service, s"${tcsTop.value.value}pwfs2")
      oig  <- buildProbeTrackingChannels(service, tcsTop, "Oiwfs")
      op   <- buildProbeChannels(service, s"${tcsTop.value.value}oiwfs")
      p1   <- WfsChannels.build(service, tcsTop, "pwfs1", "p1")
      p2   <- WfsChannels.build(service, tcsTop, "pwfs2", "p2")
      oi   <- WfsChannels.build(service, tcsTop, "oiwfs", "oi")
      gm   <- ProbeGuideModeChannels.build(service, tcsTop)
      os   <- OiwfsSelectChannels.build(service, tcsTop)
      p1gs <- buildProbeTrackingStateChannels(service, tcsTop, "Pwfs1")
      p2gs <- buildProbeTrackingStateChannels(service, tcsTop, "Pwfs2")
      oigs <- buildProbeTrackingStateChannels(service, tcsTop, "Oiwfs")
      p1uw <- service.getChannel[CadDirective](tcsTop.value, "pwfs1Unwrap.DIR")
      p2uw <- service.getChannel[CadDirective](tcsTop.value, "pwfs2Unwrap.DIR")
      p1mc <- PwfsMechCmdChannels.build(service, tcsTop, "pwfs1")
      p2mc <- PwfsMechCmdChannels.build(service, tcsTop, "pwfs2")
    } yield GuideProbesChannels(
      p1ProbeTracking = p1g,
      p1Probe = p1p,
      p2ProbeTracking = p2g,
      p2Probe = p2p,
      oiProbeTracking = oig,
      oiProbe = op,
      pwfs1 = p1,
      pwfs2 = p2,
      oiwfs = oi,
      probeGuideMode = gm,
      oiwfsSelect = os,
      p1ProbeTrackingState = p1gs,
      p2ProbeTrackingState = p2gs,
      oiProbeTrackingState = oigs,
      pwfs1Mechs = p1mc,
      pwfs2Mechs = p2mc,
      pwfs1UnwrapDir = p1uw,
      pwfs2UnwrapDir = p2uw
    )
  }

  /** Guide loops configuration and control. */
  case class GuidingChannels[F[_]](
    m1Guide:             Channel[F, String],
    m1GuideConfig:       M1GuideConfigChannels[F],
    m2Guide:             Channel[F, String],
    m2GuideMode:         Channel[F, String],
    m2GuideConfig:       M2GuideConfigChannels[F],
    m2GuideReset:        Channel[F, CadDirective],
    mountGuide:          MountGuideChannels[F],
    guide:               GuideConfigStatusChannels[F],
    absorbGuideDir:      Channel[F, CadDirective],
    zeroGuideDir:        Channel[F, CadDirective],
    zeroRotatorGuideDir: Channel[F, CadDirective]
  )

  object GuidingChannels {
    def build[F[_]](
      service: EpicsService[F],
      tcsTop:  TcsTop
    ): Resource[F, GuidingChannels[F]] = for {
      m1g  <- service.getChannel[String](tcsTop.value, "m1GuideMode.A")
      m1gc <- M1GuideConfigChannels.build(service, tcsTop)
      m2g  <- service.getChannel[String](tcsTop.value, "m2GuideControl.A")
      m2gm <- service.getChannel[String](tcsTop.value, "m2GuideMode.B")
      m2gc <- M2GuideConfigChannels.build(service, tcsTop)
      m2gr <- service.getChannel[CadDirective](tcsTop.value, s"m2GuideReset$DirSuffix")
      mng  <- MountGuideChannels.build(service, tcsTop)
      gd   <- GuideConfigStatusChannels.build(service, tcsTop)
      abgd <- service.getChannel[CadDirective](tcsTop.value, "absorbGuide.DIR")
      zgud <- service.getChannel[CadDirective](tcsTop.value, "zeroGuide.DIR")
      zrg  <- service.getChannel[CadDirective](tcsTop.value, "zeroRotGuide.DIR")
    } yield GuidingChannels(
      m1Guide = m1g,
      m1GuideConfig = m1gc,
      m2Guide = m2g,
      m2GuideMode = m2gm,
      m2GuideConfig = m2gc,
      m2GuideReset = m2gr,
      mountGuide = mng,
      guide = gd,
      absorbGuideDir = abgd,
      zeroGuideDir = zgud,
      zeroRotatorGuideDir = zrg
    )
  }

  /** Origin, offsets and pointing adjustments. */
  case class OffsetsChannels[F[_]](
    origin:                   OriginChannels[F],
    targetAdjust:             AdjustChannels[F],
    targetOffsetAbsorb:       OffsetCommandChannels[F],
    targetOffsetClear:        OffsetCommandChannels[F],
    originAdjust:             AdjustChannels[F],
    originOffsetAbsorb:       OffsetCommandChannels[F],
    originOffsetClear:        OffsetCommandChannels[F],
    pointingAdjust:           PointingModelAdjustChannels[F],
    pointingAdjustmentState:  PointingCorrections[F],
    pointingConfig:           PointingConfigChannels[F],
    focalPlaneOffsetCommandA: FocalPlaneOffsetCommandChannels[F],
    focalPlaneOffsetCommandB: FocalPlaneOffsetCommandChannels[F],
    focalPlaneOffsetAX:       Channel[F, Double],
    focalPlaneOffsetAY:       Channel[F, Double],
    instrAA:                  Channel[F, Double]
  )

  object OffsetsChannels {
    def build[F[_]](
      service: EpicsService[F],
      tcsTop:  TcsTop
    ): Resource[F, OffsetsChannels[F]] = for {
      org   <- buildOriginChannels(service, tcsTop)
      trad  <- AdjustChannels.build(service, tcsTop, "target")
      trab  <- OffsetCommandChannels.build(service, tcsTop, "absorb")
      trcl  <- OffsetCommandChannels.build(service, tcsTop, "clear")
      orad  <- AdjustChannels.build(service, tcsTop, "po")
      orab  <- OffsetCommandChannels.build(service, tcsTop, "absorbPo")
      orcl  <- OffsetCommandChannels.build(service, tcsTop, "clearPo")
      pmad  <- PointingModelAdjustChannels.build(service, tcsTop, "collAdjust")
      padj  <- PointingCorrections.build(service, tcsTop)
      pncf  <- PointingConfigChannels.build(service, tcsTop)
      ioffA <- FocalPlaneOffsetCommandChannels.build(service, tcsTop, "offsetPoA1")
      ioffB <- FocalPlaneOffsetCommandChannels.build(service, tcsTop, "offsetPoB1")
      iaa   <- service.getChannel[Double](tcsTop.value, "sad:instrAA.VAL")
      ioax  <- service.getChannel[Double](tcsTop.value, "offsetPoA1.VALA")
      ioay  <- service.getChannel[Double](tcsTop.value, "offsetPoA1.VALB")
    } yield OffsetsChannels(
      origin = org,
      targetAdjust = trad,
      targetOffsetAbsorb = trab,
      targetOffsetClear = trcl,
      originAdjust = orad,
      originOffsetAbsorb = orab,
      originOffsetClear = orcl,
      pointingAdjust = pmad,
      pointingAdjustmentState = padj,
      pointingConfig = pncf,
      focalPlaneOffsetCommandA = ioffA,
      focalPlaneOffsetCommandB = ioffB,
      focalPlaneOffsetAX = ioax,
      focalPlaneOffsetAY = ioay,
      instrAA = iaa
    )
  }

  /** Enclosure, focus, M1, M2, chopping and AG mechanisms. */
  case class MechanismsChannels[F[_]](
    enclosure:       EnclosureChannels[F],
    enclosureState:  EnclosureStateChannels[F],
    focusOffset:     Channel[F, String],
    focusOffsetB:    Channel[F, String],
    m2Follow:        Channel[F, String],
    m2Baffles:       M2BafflesChannels[F],
    hrwfsMech:       AgMechChannels[F],
    scienceFoldMech: AgMechChannels[F],
    aoFoldMech:      AgMechChannels[F],
    m1Channels:      M1Channels[F],
    chopConfig:      ChopConfigChannels[F],
    chopRelative:    ChopRelativeChannels[F]
  )

  object MechanismsChannels {
    def build[F[_]](
      service: EpicsService[F],
      tcsTop:  TcsTop,
      m1Top:   M1Top
    ): Resource[F, MechanismsChannels[F]] = for {
      ecs   <- EnclosureChannels.build(service, tcsTop)
      foc   <- service.getChannel[String](tcsTop.value, "dtelFocus.A")
      focB  <- service.getChannel[String](tcsTop.value, "dtelFocus.B")
      m2f   <- service.getChannel[String](tcsTop.value, "m2Follow.A")
      bf    <- M2BafflesChannels.build(service, tcsTop)
      hrm   <- AgMechChannels.build(service, s"${tcsTop.value}hrwfs")
      sfm   <- AgMechChannels.build(service, s"${tcsTop.value}scienceFold")
      aom   <- AgMechChannels.build(service, s"${tcsTop.value}aoFold")
      m1    <- M1Channels.build(service, tcsTop, m1Top)
      chcf  <- ChopConfigChannels.build(service, tcsTop)
      chrl  <- ChopRelativeChannels.build(service, tcsTop)
      encst <- EnclosureStateChannels.build(service, tcsTop)
    } yield MechanismsChannels(
      enclosure = ecs,
      enclosureState = encst,
      focusOffset = foc,
      focusOffsetB = focB,
      m2Follow = m2f,
      m2Baffles = bf,
      hrwfsMech = hrm,
      scienceFoldMech = sfm,
      aoFoldMech = aom,
      m1Channels = m1,
      chopConfig = chcf,
      chopRelative = chrl
    )
  }

  /** Adaptive optics (Altair) control. */
  case class AoChannels[F[_]](
    useAo:              Channel[F, String],
    aoFieldLens:        Channel[F, String],
    aoFieldLensPrepare: Channel[F, String],
    aoFollow:           Channel[F, String],
    aoPark:             Channel[F, String],
    aoFlatten:          Channel[F, String],
    aoCorrect:          Channel[F, String],
    aoCorrectMatrix:    Channel[F, String],
    aoCorrectGains:     Channel[F, String],
    aoEntShutter:       Channel[F, String],
    aoExitShutter:      Channel[F, String],
    aoDeployAdc:        Channel[F, String],
    aoAdcRotator:       Channel[F, String],
    aoAdcZenithDist:    Channel[F, String],
    aoAdcWavelength:    Channel[F, String],
    aoAdcAdjust:        Channel[F, String],
    aoCmX:              Channel[F, String],
    aoCmY:              Channel[F, String],
    aoCmSeeing:         Channel[F, String],
    aoCmMagnitude:      Channel[F, String],
    aoCmWindSpeed:      Channel[F, String],
    aoDemandX:          Channel[F, Double],
    aoDemandY:          Channel[F, Double],
    demandElevation:    Channel[F, String]
  )

  object AoChannels {
    def build[F[_]](
      service: EpicsService[F],
      tcsTop:  TcsTop
    ): Resource[F, AoChannels[F]] = for {
      uao   <- service.getChannel[String](tcsTop.value, "configureForAO.A")
      aofl  <- service.getChannel[String](tcsTop.value, "aoMoveAStar.A")
      aoflp <- service.getChannel[String](tcsTop.value, "aoPrepareCm.F")
      aofo  <- service.getChannel[String](tcsTop.value, "aoFollow.A")
      aopk  <- service.getChannel[String](tcsTop.value, "aoPark.A")
      aofl2 <- service.getChannel[String](tcsTop.value, "aoFlatten.A")
      aoco  <- service.getChannel[String](tcsTop.value, "aoCorrect.A")
      aocm  <- service.getChannel[String](tcsTop.value, "aoCorrect.B")
      aocg  <- service.getChannel[String](tcsTop.value, "aoCorrect.C")
      aoens <- service.getChannel[String](tcsTop.value, "aoEntShutter.A")
      aoexs <- service.getChannel[String](tcsTop.value, "aoExitShutter.A")
      adcd  <- service.getChannel[String](tcsTop.value, "aoDeployAdc.A")
      adcr  <- service.getChannel[String](tcsTop.value, "aoMoveAdc.A")
      adcz  <- service.getChannel[String](tcsTop.value, "aoMoveAdc.B")
      adcw  <- service.getChannel[String](tcsTop.value, "aoMoveAdc.C")
      adca  <- service.getChannel[String](tcsTop.value, "aoMoveAdc.D")
      cmx   <- service.getChannel[String](tcsTop.value, "aoPrepareCm.A")
      cmy   <- service.getChannel[String](tcsTop.value, "aoPrepareCm.B")
      cms   <- service.getChannel[String](tcsTop.value, "aoPrepareCm.C")
      cmm   <- service.getChannel[String](tcsTop.value, "aoPrepareCm.D")
      cmw   <- service.getChannel[String](tcsTop.value, "aoPrepareCm.E")
      aodx  <- service.getChannel[Double](tcsTop.value, "drives:driveAOS.VALC")
      aody  <- service.getChannel[Double](tcsTop.value, "drives:driveAOS.VALB")
      del   <- service.getChannel[String](tcsTop.value, "sad:demandEl.VAL")
    } yield AoChannels(
      useAo = uao,
      aoFieldLens = aofl,
      aoFieldLensPrepare = aoflp,
      aoFollow = aofo,
      aoPark = aopk,
      aoFlatten = aofl2,
      aoCorrect = aoco,
      aoCorrectMatrix = aocm,
      aoCorrectGains = aocg,
      aoEntShutter = aoens,
      aoExitShutter = aoexs,
      aoDeployAdc = adcd,
      aoAdcRotator = adcr,
      aoAdcZenithDist = adcz,
      aoAdcWavelength = adcw,
      aoAdcAdjust = adca,
      aoCmX = cmx,
      aoCmY = cmy,
      aoCmSeeing = cms,
      aoCmMagnitude = cmm,
      aoCmWindSpeed = cmw,
      aoDemandX = aodx,
      aoDemandY = aody,
      demandElevation = del
    )
  }

  /**
   * Builds all TCS channels: the telltale channel and each channel group.
   *
   * @param service
   *   Epics service to handle channels
   * @param tcsTop
   *   Prefix string of the TCS epics channels
   * @param m1Top
   *   Prefix string of the M1 epics channels
   */
  def buildChannels[F[_]](
    service: EpicsService[F],
    tcsTop:  TcsTop,
    m1Top:   M1Top
  ): Resource[F, TcsChannels[F]] = {
    def telltaleChannel(top: NonEmptyString, channel: String): Resource[F, TelltaleChannel[F]] =
      service.getChannel[String](top, channel).map(TelltaleChannel(sysName, _))

    for {
      tt         <- telltaleChannel(tcsTop.value, "sad:health.VAL")
      mount      <- MountChannels.build(service, tcsTop)
      targets    <- TargetsChannels.build(service, tcsTop)
      probes     <- GuideProbesChannels.build(service, tcsTop)
      guiding    <- GuidingChannels.build(service, tcsTop)
      offsets    <- OffsetsChannels.build(service, tcsTop)
      mechanisms <- MechanismsChannels.build(service, tcsTop, m1Top)
      ao         <- AoChannels.build(service, tcsTop)
    } yield TcsChannels[F](tt, mount, targets, probes, guiding, offsets, mechanisms, ao)
  }
}
