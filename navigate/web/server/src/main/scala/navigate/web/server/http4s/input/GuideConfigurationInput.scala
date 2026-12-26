// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package navigate.web.server.http4s.input

import cats.syntax.all.*
import grackle.Result
import grackle.syntax.*
import lucuma.core.enums.AltairMode
import lucuma.core.enums.ComaOption
import lucuma.core.enums.MountGuideOption
import lucuma.core.model.M1GuideConfig
import lucuma.core.model.M2GuideConfig
import lucuma.core.model.ProbeGuide
import lucuma.core.model.TelescopeGuideConfig
import lucuma.odb.graphql.binding.*
import lucuma.odb.graphql.input.TimeSpanInput
import navigate.model.AltairGuideConfig
import navigate.model.AltairGuideMode
import navigate.model.AltairSfoGuideConfig
import navigate.model.AltairTtgsGuideConfig
import navigate.server.tcs.AltairGuideDefaults

object ProbeGuideInput:

  /** An empty probe guide input means that no probe guide is requested. */
  val Binding: Matcher[Option[ProbeGuide]] =
    ObjectFieldsBinding.rmap:
      case List(
            GuideProbeBinding.Option("from", rFrom),
            GuideProbeBinding.Option("to", rTo)
          ) =>
        (rFrom, rTo).parFlatMapN:
          case (Some(from), Some(to)) => ProbeGuide(from, to).some.success
          case (None, None)           => none[ProbeGuide].success
          case _                      => Matcher.validationFailure("Both from and to must be specified.")

object AltairTtgsGuideInput:

  val Binding: Matcher[AltairTtgsGuideConfig] =
    ObjectFieldsBinding.rmap:
      case List(FloatBinding.Option("magnitude", rMagnitude)) =>
        rMagnitude.map(AltairTtgsGuideConfig.apply)

object AltairSfoGuideInput:

  val Binding: Matcher[AltairSfoGuideConfig] =
    ObjectFieldsBinding.rmap:
      case List(TimeSpanInput.Binding.Option("exposure", rExposure)) =>
        rExposure.map(AltairSfoGuideConfig.apply)

object AltairNgsGuideInput:

  val Binding: Matcher[AltairGuideMode] =
    ObjectFieldsBinding.rmap:
      case List(BooleanBinding.Option("oiBlend", rBlend)) =>
        rBlend.map(b => AltairGuideMode.Ngs(b.getOrElse(false)))

object AltairLgsGuideInput:

  val Binding: Matcher[AltairGuideMode] =
    ObjectFieldsBinding.rmap:
      case List(
            AltairTtgsGuideInput.Binding.Option("ttgs", rTtgs),
            AltairSfoGuideInput.Binding.Option("sfo", rSfo)
          ) =>
        (rTtgs, rSfo).parMapN(AltairGuideMode.Lgs.apply)

object AltairLgsP1GuideInput:

  val Binding: Matcher[AltairGuideMode] =
    ObjectFieldsBinding.rmap:
      case List(BooleanBinding("p1TipTiltFocus", rP1)) =>
        rP1.map(AltairGuideMode.LgsP1.apply)

object AltairGuideInput:

  val Binding: Matcher[AltairGuideConfig] =
    ObjectFieldsBinding.rmap:
      case List(
            BooleanBinding("correct", rCorrect),
            AltairModeBinding("mode", rMode),
            TimeSpanInput.Binding.Option("aoExposure", rAoExposure),
            AltairNgsGuideInput.Binding.Option("ngs", rNgs),
            AltairLgsGuideInput.Binding.Option("lgs", rLgs),
            AltairLgsP1GuideInput.Binding.Option("lgsP1", rLgsP1)
          ) =>
        (rCorrect, rMode, rAoExposure, rNgs, rLgs, rLgsP1).parFlatMapN {
          (correct, mode, aoExposure, ngs, lgs, lgsP1) =>
            // The parameters of the mode that was asked for are the only ones allowed.
            val (name, selected) = mode match
              case AltairMode.Ngs   => ("NGS", ngs.orElse(AltairGuideMode.Ngs(false).some))
              case AltairMode.Lgs   => ("LGS", lgs)
              case AltairMode.LgsP1 => ("LGS_P1", lgsP1)

            val others = List("ngs" -> ngs, "lgs" -> lgs, "lgsP1" -> lgsP1)
              .collect { case (key, Some(p)) if !selected.contains(p) => key }

            val validExposure = aoExposure.forall(e =>
              AltairGuideDefaults.AoExposuresMs.exists(_ * 1000L === e.toMicroseconds)
            )

            (others, selected) match
              case _ if !validExposure =>
                Matcher.validationFailure("aoExposure must be 1, 2, 5, 10 or 20 ms")
              case (key :: _, _)       =>
                Matcher.validationFailure(s"$key is not valid in the Altair mode $name")
              case (Nil, None)         =>
                Matcher.validationFailure(s"The parameters for the Altair mode $name are required")
              case (Nil, Some(p))      =>
                AltairGuideConfig(correct, p, aoExposure).success
        }

object GuideConfigurationInput:

  /** The guide configuration of the telescope, and the Altair parameters that go with it. */
  val Binding: Matcher[(TelescopeGuideConfig, Option[AltairGuideConfig])] =
    ObjectFieldsBinding.rmap:
      case List(
            TipTiltSourceBinding.List.Option("m2Inputs", rM2Inputs),
            BooleanBinding.Option("m2Coma", rM2Coma),
            M1SourceBinding.Option("m1Input", rM1Input),
            BooleanBinding("mountOffload", rMountOffload),
            BooleanBinding("daytimeMode", rDaytimeMode),
            ProbeGuideInput.Binding.Option("probeGuide", rProbeGuide),
            AltairGuideInput.Binding.Option("altair", rAltair)
          ) =>
        (rM2Inputs, rM2Coma, rM1Input, rMountOffload, rDaytimeMode, rProbeGuide, rAltair)
          .parFlatMapN:
            (m2Inputs, m2Coma, m1Input, mountOffload, daytimeMode, probeGuide, altair) =>
              val m2        = m2Inputs.orEmpty
              val telescope = TelescopeGuideConfig(
                MountGuideOption(mountOffload),
                m1Input.fold(M1GuideConfig.M1GuideOff)(M1GuideConfig.M1GuideOn(_)),
                if m2.isEmpty then M2GuideConfig.M2GuideOff
                else
                  M2GuideConfig.M2GuideOn(
                    ComaOption(m2Coma.contains(true) && m1Input.isDefined),
                    m2.toSet
                  )
                ,
                daytimeMode.some,
                probeGuide.flatten
              )

              (telescope, altair).success
