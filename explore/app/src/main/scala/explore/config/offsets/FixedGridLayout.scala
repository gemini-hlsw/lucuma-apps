// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.config.offsets

import lucuma.core.enums.FixedGridShape
import lucuma.core.geom.OffsetGenerator
import lucuma.core.util.Display
import lucuma.core.util.Enumerated
import monocle.Lens

/** Shape choices offered in the editor, each a grid shape with or without its center. */
enum FixedGridLayout(
  val tag:           String,
  val shortName:     String,
  val shape:         FixedGridShape,
  val includeCenter: Boolean
) derives Enumerated:
  case TwoByTwo extends FixedGridLayout("two_by_two", "2×2", FixedGridShape.TwoByTwo, false)
  case TwoByTwoCenter
      extends FixedGridLayout("two_by_two_center", "2×2 + center", FixedGridShape.TwoByTwo, true)
  case ThreeByThree
      extends FixedGridLayout("three_by_three", "3×3", FixedGridShape.ThreeByThree, false)
  case ThreeByThreeCenter
      extends FixedGridLayout(
        "three_by_three_center",
        "3×3 + center",
        FixedGridShape.ThreeByThree,
        true
      )

object FixedGridLayout:
  val fromFixedGrid: Lens[OffsetGenerator.FixedGrid, FixedGridLayout] =
    Lens[OffsetGenerator.FixedGrid, FixedGridLayout](g =>
      g.shape match
        case FixedGridShape.TwoByTwo if g.includeCenter     => TwoByTwoCenter
        case FixedGridShape.TwoByTwo                        => TwoByTwo
        case FixedGridShape.ThreeByThree if g.includeCenter => ThreeByThreeCenter
        case FixedGridShape.ThreeByThree                    => ThreeByThree
    )(l => _.copy(shape = l.shape, includeCenter = l.includeCenter))

  given Display[FixedGridLayout] = Display.byShortName(_.shortName)
