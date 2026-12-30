// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.config.offsets

import cats.data.NonEmptyList
import cats.syntax.option.*
import lucuma.core.enums.FixedGridShape
import lucuma.core.enums.RandomOffsetShape
import lucuma.core.geom.OffsetGenerator
import lucuma.core.math.*
import lucuma.core.math.syntax.int.*
import lucuma.core.model.sequence.TelescopeConfig
import lucuma.core.util.Display
import lucuma.core.util.Enumerated
import lucuma.schemas.model.TelescopeConfigGenerator
import monocle.Optional

enum TelescopeConfigGeneratorType(
  val tag:       String,
  val shortName: String,
  val init:      Option[TelescopeConfigGenerator]
) derives Enumerated:
  /** `init`, with a random generator filling `shape`. */
  def initWith(shape: RandomOffsetShape): Option[TelescopeConfigGenerator] =
    init.map(TelescopeConfigGeneratorType.randomShape.replace(shape))

  case NoOffsets extends TelescopeConfigGeneratorType("none", "No Offsets", none)
  case Explicit
      extends TelescopeConfigGeneratorType(
        "explicit",
        "Explicit",
        TelescopeConfigGenerator.Enumerated(NonEmptyList.one(TelescopeConfig.Default)).some
      )
  case Uniform
      extends TelescopeConfigGeneratorType(
        "uniform",
        "Uniform",
        TelescopeConfigGenerator
          .FromOffsetGenerator:
            OffsetGenerator.Uniform(Offset.Zero, Offset.Zero)
          .some
      )
  case Spiral
      extends TelescopeConfigGeneratorType(
        "spiral",
        "Spiral",
        TelescopeConfigGenerator
          .FromOffsetGenerator:
            OffsetGenerator.Spiral(Angle.Angle0, Offset.Zero)
          .some
      )
  case Random
      extends TelescopeConfigGeneratorType(
        "random",
        "Random",
        TelescopeConfigGenerator
          .FromOffsetGenerator:
            OffsetGenerator.Random(Angle.Angle0, Offset.Zero)
          .some
      )
  case FixedGrid
      extends TelescopeConfigGeneratorType(
        "fixed_grid",
        "Fixed Grid",
        TelescopeConfigGenerator
          .FromOffsetGenerator:
            OffsetGenerator.FixedGrid(FixedGridShape.ThreeByThree, 10.arcsec, 10.arcsec)
          .some
      )

object TelescopeConfigGeneratorType:
  val randomShape: Optional[TelescopeConfigGenerator, RandomOffsetShape] =
    TelescopeConfigGenerator.fromOffsetGenerator
      .andThen(TelescopeConfigGenerator.FromOffsetGenerator.offsetGenerator)
      .andThen(OffsetGenerator.random)
      .andThen(OffsetGenerator.Random.shape)

  def fromTelescopeConfigGenerator(
    og: Option[TelescopeConfigGenerator]
  ): TelescopeConfigGeneratorType =
    og match
      case None                                                         =>
        TelescopeConfigGeneratorType.NoOffsets
      case Some(TelescopeConfigGenerator.Enumerated(_))                 =>
        TelescopeConfigGeneratorType.Explicit
      case Some(TelescopeConfigGenerator.FromOffsetGenerator(og, _, _)) =>
        og match
          case _: OffsetGenerator.Uniform   => TelescopeConfigGeneratorType.Uniform
          case _: OffsetGenerator.Spiral    => TelescopeConfigGeneratorType.Spiral
          case _: OffsetGenerator.Random    => TelescopeConfigGeneratorType.Random
          case _: OffsetGenerator.FixedGrid => TelescopeConfigGeneratorType.FixedGrid

  given Display[TelescopeConfigGeneratorType] = Display.byShortName(_.shortName)
