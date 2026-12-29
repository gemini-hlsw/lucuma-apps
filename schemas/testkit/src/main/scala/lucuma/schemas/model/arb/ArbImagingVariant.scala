// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.schemas.model.arb

import cats.data.NonEmptyList
import cats.laws.discipline.arbitrary.*
import cats.syntax.option.*
import eu.timepit.refined.scalacheck.all.given
import eu.timepit.refined.types.numeric.NonNegInt
import eu.timepit.refined.types.numeric.PosInt
import lucuma.core.enums.OffsetPurpose
import lucuma.core.enums.StepGuideState
import lucuma.core.enums.WavelengthOrder
import lucuma.core.math.Offset
import lucuma.core.math.arb.ArbOffset
import lucuma.core.math.arb.ArbOffset.given
import lucuma.core.model.sequence.imaging.Segment
import lucuma.core.util.arb.ArbEnumerated.given
import lucuma.schemas.model.ImagingPattern
import lucuma.schemas.model.ImagingVariant
import lucuma.schemas.model.TelescopeConfigGenerator
import org.scalacheck.Arbitrary
import org.scalacheck.Arbitrary.arbitrary
import org.scalacheck.Cogen
import org.scalacheck.Gen

import ArbTelescopeConfigGenerator.given

trait ArbImagingVariant:
  given Arbitrary[Segment] = Arbitrary:
    for
      generator <- arbitrary[NonNegInt]
      purpose   <- arbitrary[OffsetPurpose]
      count     <- arbitrary[Option[PosInt]]
      guiding   <- arbitrary[Option[StepGuideState]]
      exposures <- arbitrary[Option[PosInt]]
    yield Segment(generator.value, purpose, guiding, count, exposures)

  /** A sky generator only when there are sky positions, as the editor keeps it. */
  given Arbitrary[ImagingPattern.SkyBracket] = Arbitrary:
    for
      offsets    <- arbitrary[Option[TelescopeConfigGenerator]]
      skyCount   <- arbitrary[NonNegInt]
      skyOffsets <- arbitrary[Option[TelescopeConfigGenerator]]
    yield ImagingPattern.SkyBracket(
      offsets,
      skyCount,
      if skyCount.value == 0 then none else skyOffsets
    )

  given Arbitrary[ImagingPattern] = Arbitrary:
    Gen.oneOf(
      arbitrary[ImagingPattern.SkyBracket].map(_.toPattern),
      for
        generators <- arbitrary[List[Option[TelescopeConfigGenerator]]]
        segments   <- arbitrary[NonEmptyList[Segment]]
      yield ImagingPattern(generators, segments)
    )

  val genGrouped: Gen[ImagingVariant.Grouped] =
    for
      order              <- arbitrary[WavelengthOrder]
      pattern            <- arbitrary[ImagingPattern]
      roundUp            <- arbitrary[Boolean]
      exposuresPerOffset <- arbitrary[PosInt]
    yield ImagingVariant.Grouped(order, pattern, roundUp, exposuresPerOffset)

  val genInterleaved: Gen[ImagingVariant.Interleaved] =
    for
      pattern            <- arbitrary[ImagingPattern]
      roundUp            <- arbitrary[Boolean]
      exposuresPerOffset <- arbitrary[PosInt]
    yield ImagingVariant.Interleaved(pattern, roundUp, exposuresPerOffset)

  val genPreImaging: Gen[ImagingVariant.PreImaging] =
    for
      offset1            <- arbitrary[Offset]
      offset2            <- arbitrary[Offset]
      offset3            <- arbitrary[Offset]
      offset4            <- arbitrary[Offset]
      exposuresPerOffset <- arbitrary[PosInt]
    yield ImagingVariant.PreImaging(offset1, offset2, offset3, offset4, exposuresPerOffset)

  given Arbitrary[ImagingVariant] =
    Arbitrary[ImagingVariant]:
      Gen.oneOf(genGrouped, genInterleaved, genPreImaging)

  given Cogen[Segment] =
    Cogen[(Int, OffsetPurpose, Option[PosInt], Option[StepGuideState], Option[PosInt])]
      .contramap(s => (s.generatorIdx, s.purpose, s.count, s.guiding, s.exposuresPerOffset))

  given Cogen[ImagingPattern] =
    Cogen[(List[Option[TelescopeConfigGenerator]], NonEmptyList[Segment])]
      .contramap(p => (p.generators, p.segments))

  given Cogen[ImagingVariant.Grouped] =
    Cogen[(WavelengthOrder, ImagingPattern, Boolean, PosInt)]
      .contramap(o => (o.order, o.pattern, o.roundUp, o.exposuresPerOffset))

  given Cogen[ImagingVariant.Interleaved] =
    Cogen[(ImagingPattern, Boolean, PosInt)]
      .contramap(o => (o.pattern, o.roundUp, o.exposuresPerOffset))

  given Cogen[ImagingVariant.PreImaging] =
    Cogen[(Offset, Offset, Offset, Offset, PosInt)].contramap(o =>
      (o.offset1, o.offset2, o.offset3, o.offset4, o.exposuresPerOffset)
    )

  given Cogen[ImagingVariant] =
    Cogen[
      Either[
        ImagingVariant.Grouped,
        Either[
          ImagingVariant.Interleaved,
          ImagingVariant.PreImaging
        ]
      ]
    ].contramap:
      case g: ImagingVariant.Grouped     => Left(g)
      case i: ImagingVariant.Interleaved => Right(Left(i))
      case p: ImagingVariant.PreImaging  => Right(Right(p))

object ArbImagingVariant extends ArbImagingVariant
