// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package observe.model.arb

import lucuma.core.enums.ScorpioFilter
import lucuma.core.model.sequence.Step
import lucuma.core.util.TimeSpan
import lucuma.core.util.arb.ArbEnumerated.given
import lucuma.core.util.arb.ArbTimeSpan.given
import lucuma.core.util.arb.ArbUid.given
import observe.model.*
import observe.model.ObserveStage.given
import observe.model.dhs.ImageFileId
import org.scalacheck.Arbitrary
import org.scalacheck.Arbitrary.*
import org.scalacheck.Cogen
import org.scalacheck.Gen

import ArbDhsTypes.given
import ArbNsSubexposure.given

trait ArbStepProgress:
  given Arbitrary[StepProgress.Regular] =
    Arbitrary:
      for
        s <- arbitrary[Step.Id]
        t <- arbitrary[TimeSpan]
        r <- arbitrary[TimeSpan]
        v <- arbitrary[ObserveStage]
      yield StepProgress.Regular(s, t, r, v)

  given Cogen[StepProgress.Regular] =
    Cogen[(Step.Id, TimeSpan, TimeSpan, ObserveStage)]
      .contramap(x => (x.stepId, x.total, x.remaining, x.stage))

  given Arbitrary[StepProgress.NodAndShuffle] =
    Arbitrary:
      for
        s <- arbitrary[Step.Id]
        t <- arbitrary[TimeSpan]
        r <- arbitrary[TimeSpan]
        v <- arbitrary[ObserveStage]
        u <- arbitrary[NsSubexposure]
      yield StepProgress.NodAndShuffle(s, t, r, v, u)

  given Cogen[StepProgress.NodAndShuffle] =
    Cogen[(Step.Id, TimeSpan, TimeSpan, ObserveStage, NsSubexposure)]
      .contramap(x => (x.stepId, x.total, x.remaining, x.stage, x.sub))

  given Arbitrary[FileProgress] =
    Arbitrary:
      for
        f <- arbitrary[ImageFileId]
        c <- arbitrary[Option[ScorpioFilter]]
        e <- arbitrary[Option[Int]]
        t <- arbitrary[Option[TimeSpan]]
        r <- arbitrary[Option[TimeSpan]]
        s <- arbitrary[FileStage]
        o <- arbitrary[Boolean]
      yield FileProgress(f, c, e, t, r, s, o)

  given Cogen[FileProgress] =
    Cogen[(String, Option[ScorpioFilter], Option[Int], Option[TimeSpan], FileStage, Boolean)]
      .contramap(x => (x.file.value, x.channel, x.exposure, x.remaining, x.stage, x.overdue))

  given Arbitrary[StepProgress.Files] =
    Arbitrary:
      for
        s <- arbitrary[Step.Id]
        t <- arbitrary[TimeSpan]
        r <- arbitrary[TimeSpan]
        v <- arbitrary[ObserveStage]
        e <- Gen.choose(0, 20)
        f <- Gen.listOfN(3, arbitrary[FileProgress])
      yield StepProgress.Files(s, t, r, v, e, f)

  given Cogen[StepProgress.Files] =
    Cogen[(Step.Id, TimeSpan, TimeSpan, ObserveStage, Int, List[FileProgress])]
      .contramap(x => (x.stepId, x.total, x.remaining, x.stage, x.expected, x.files))

  given Arbitrary[StepProgress] =
    Arbitrary:
      Gen.oneOf(
        arbitrary[StepProgress.Regular],
        arbitrary[StepProgress.NodAndShuffle],
        arbitrary[StepProgress.Files]
      )

  given Cogen[StepProgress] =
    Cogen[Either[StepProgress.Regular, Either[StepProgress.NodAndShuffle, StepProgress.Files]]]
      .contramap:
        case x @ StepProgress.Regular(_, _, _, _)          => Left(x)
        case x @ StepProgress.NodAndShuffle(_, _, _, _, _) => Right(Left(x))
        case x @ StepProgress.Files(_, _, _, _, _, _)      => Right(Right(x))

object ArbStepProgress extends ArbStepProgress
