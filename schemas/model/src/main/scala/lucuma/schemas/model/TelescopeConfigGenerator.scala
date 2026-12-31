// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.schemas.model

import cats.Eq
import cats.data.NonEmptyList
import cats.derived.*
import cats.syntax.option.*
import eu.timepit.refined.cats.given
import eu.timepit.refined.types.numeric.PosInt
import lucuma.core.geom.OffsetGenerator
import lucuma.core.model.sequence.TelescopeConfig
import monocle.Focus
import monocle.Iso
import monocle.Lens
import monocle.Prism
import monocle.macros.GenPrism

enum TelescopeConfigGenerator derives Eq:
  case Enumerated(values: NonEmptyList[TelescopeConfig]) extends TelescopeConfigGenerator

  /**
   * `seed` applies to random and spiral. `count` applies to random, spiral and uniform: when set,
   * that many positions are generated once and then repeat.
   */
  case FromOffsetGenerator(
    offsetGenerator: OffsetGenerator,
    seed:            Option[Long] = None,
    count:           Option[PosInt] = None
  ) extends TelescopeConfigGenerator

  /** Gives a random or spiral generator a seed when it has none. */
  def seeded(newSeed: => Long): TelescopeConfigGenerator =
    this match
      case g @ FromOffsetGenerator(_: (OffsetGenerator.Random | OffsetGenerator.Spiral), None, _) =>
        g.copy(seed = newSeed.some)
      case g                                                                                      => g

object TelescopeConfigGenerator:
  val enumerated: Prism[TelescopeConfigGenerator, Enumerated]                   =
    GenPrism[TelescopeConfigGenerator, Enumerated]
  val fromOffsetGenerator: Prism[TelescopeConfigGenerator, FromOffsetGenerator] =
    GenPrism[TelescopeConfigGenerator, FromOffsetGenerator]

  object Enumerated:
    val values: Iso[TelescopeConfigGenerator.Enumerated, NonEmptyList[TelescopeConfig]] =
      Focus[TelescopeConfigGenerator.Enumerated](_.values)

  object FromOffsetGenerator:
    val offsetGenerator: Lens[TelescopeConfigGenerator.FromOffsetGenerator, OffsetGenerator] =
      Focus[TelescopeConfigGenerator.FromOffsetGenerator](_.offsetGenerator)
    val count: Lens[TelescopeConfigGenerator.FromOffsetGenerator, Option[PosInt]]            =
      Focus[TelescopeConfigGenerator.FromOffsetGenerator](_.count)
