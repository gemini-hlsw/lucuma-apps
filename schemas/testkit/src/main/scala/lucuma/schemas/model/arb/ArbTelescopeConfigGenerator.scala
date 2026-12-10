// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.schemas.model.arb

import cats.data.NonEmptyList
import cats.laws.discipline.arbitrary.*
import eu.timepit.refined.scalacheck.all.given
import eu.timepit.refined.types.numeric.PosInt
import lucuma.core.geom.arb.ArbOffsetGenerator.given
import lucuma.core.model.sequence.arb.ArbTelescopeConfig.given
import lucuma.schemas.model.TelescopeConfigGenerator
import org.scalacheck.Arbitrary
import org.scalacheck.Arbitrary.arbitrary
import org.scalacheck.Cogen
import org.scalacheck.Gen

trait ArbTelescopeConfigGenerator:

  val genEnumerated: Gen[TelescopeConfigGenerator.Enumerated] =
    for {
      values <- arbitrary[NonEmptyList[lucuma.core.model.sequence.TelescopeConfig]]
    } yield TelescopeConfigGenerator.Enumerated(values)

  val genFromOffsetGenerator: Gen[TelescopeConfigGenerator.FromOffsetGenerator] =
    for {
      offsetGenerator <- arbitrary[lucuma.core.geom.OffsetGenerator]
      seed            <- arbitrary[Option[Long]]
      count           <- arbitrary[Option[PosInt]]
    } yield TelescopeConfigGenerator.FromOffsetGenerator(offsetGenerator, seed, count)

  given Arbitrary[TelescopeConfigGenerator] =
    Arbitrary[TelescopeConfigGenerator]:
      Gen.oneOf(genEnumerated, genFromOffsetGenerator)

  given Cogen[TelescopeConfigGenerator] =
    Cogen[
      Either[
        NonEmptyList[lucuma.core.model.sequence.TelescopeConfig],
        (lucuma.core.geom.OffsetGenerator, Option[Long], Option[PosInt])
      ]
    ].contramap:
      case TelescopeConfigGenerator.Enumerated(values)                 => Left(values)
      case TelescopeConfigGenerator.FromOffsetGenerator(og, seed, cnt) => Right((og, seed, cnt))

object ArbTelescopeConfigGenerator extends ArbTelescopeConfigGenerator
