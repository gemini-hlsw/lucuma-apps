// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.schemas.model

import cats.Eq
import cats.derived.*
import eu.timepit.refined.cats.given
import eu.timepit.refined.types.numeric.PosInt
import lucuma.core.enums.ImagingVariantType
import lucuma.core.enums.WavelengthOrder
import lucuma.core.math.Offset
import lucuma.core.model.sequence.gmos.imaging.DefaultPreImagingOffsets
import lucuma.refined.*
import monocle.Focus
import monocle.Lens
import monocle.Optional
import monocle.Prism
import monocle.macros.GenPrism

enum ImagingVariant(val variantType: ImagingVariantType) derives Eq:
  case Grouped(
    order:              WavelengthOrder,
    pattern:            ImagingPattern,
    roundUp:            Boolean,
    exposuresPerOffset: PosInt
  ) extends ImagingVariant(ImagingVariantType.Grouped)
  case Interleaved(
    pattern:            ImagingPattern,
    roundUp:            Boolean,
    exposuresPerOffset: PosInt
  ) extends ImagingVariant(ImagingVariantType.Interleaved)
  case PreImaging(
    offset1:            Offset,
    offset2:            Offset,
    offset3:            Offset,
    offset4:            Offset,
    exposuresPerOffset: PosInt
  ) extends ImagingVariant(ImagingVariantType.PreImaging)

  def exposuresPerOffset: PosInt

  def isPreImaging: Boolean =
    this match
      case _: PreImaging => true
      case _             => false

  /** Turns MOS pre-imaging on or off, leaving the variant alone when nothing changes. */
  def withPreImaging(enabled: Boolean): ImagingVariant =
    if enabled then toVariantType(ImagingVariantType.PreImaging)
    else if isPreImaging then toVariantType(ImagingVariantType.Grouped)
    else this

  def toVariantType(newVariantType: ImagingVariantType): ImagingVariant =
    this match
      case Grouped(_, pattern, roundUp, exposuresPerOffset)  =>
        newVariantType match
          case ImagingVariantType.Grouped     => this
          case ImagingVariantType.Interleaved => Interleaved(pattern, roundUp, exposuresPerOffset)
          case ImagingVariantType.PreImaging  =>
            PreImaging.Default.copy(exposuresPerOffset = exposuresPerOffset)
      case Interleaved(pattern, roundUp, exposuresPerOffset) =>
        newVariantType match
          case ImagingVariantType.Grouped     =>
            Grouped(WavelengthOrder.Increasing, pattern, roundUp, exposuresPerOffset)
          case ImagingVariantType.Interleaved => this
          case ImagingVariantType.PreImaging  =>
            PreImaging.Default.copy(exposuresPerOffset = exposuresPerOffset)
      case PreImaging(_, _, _, _, exposuresPerOffset)        =>
        newVariantType match
          case ImagingVariantType.Grouped     =>
            Grouped(WavelengthOrder.Increasing, ImagingPattern.Default, false, exposuresPerOffset)
          case ImagingVariantType.Interleaved =>
            Interleaved(ImagingPattern.Default, false, exposuresPerOffset)
          case ImagingVariantType.PreImaging  => this

object ImagingVariant:
  val grouped: Prism[ImagingVariant, ImagingVariant.Grouped]         =
    GenPrism[ImagingVariant, ImagingVariant.Grouped]
  val interleaved: Prism[ImagingVariant, ImagingVariant.Interleaved] =
    GenPrism[ImagingVariant, ImagingVariant.Interleaved]
  val preImaging: Prism[ImagingVariant, ImagingVariant.PreImaging]   =
    GenPrism[ImagingVariant, ImagingVariant.PreImaging]

  /** Both at once, so that changing them is a single edit. Pre-imaging has neither. */
  val patternAndRoundUp: Optional[ImagingVariant, (ImagingPattern, Boolean)] =
    Optional[ImagingVariant, (ImagingPattern, Boolean)] {
      case Grouped(_, p, r, _)  => Some((p, r))
      case Interleaved(p, r, _) => Some((p, r))
      case _: PreImaging        => None
    } { (p, r) =>
      {
        case g: Grouped     => g.copy(pattern = p, roundUp = r)
        case i: Interleaved => i.copy(pattern = p, roundUp = r)
        case v: PreImaging  => v
      }
    }

  object Grouped:
    val order: Lens[Grouped, WavelengthOrder]     = Focus[Grouped](_.order)
    val pattern: Lens[Grouped, ImagingPattern]    = Focus[Grouped](_.pattern)
    val roundUp: Lens[Grouped, Boolean]           = Focus[Grouped](_.roundUp)
    val exposuresPerOffset: Lens[Grouped, PosInt] = Focus[Grouped](_.exposuresPerOffset)

  object Interleaved:
    val pattern: Lens[Interleaved, ImagingPattern]    = Focus[Interleaved](_.pattern)
    val roundUp: Lens[Interleaved, Boolean]           = Focus[Interleaved](_.roundUp)
    val exposuresPerOffset: Lens[Interleaved, PosInt] = Focus[Interleaved](_.exposuresPerOffset)

  object PreImaging:
    val Default: PreImaging =
      val (o1, o2, o3, o4) = DefaultPreImagingOffsets
      PreImaging(o1, o2, o3, o4, 1.refined)

    val offset1: Lens[PreImaging, Offset]            = Focus[PreImaging](_.offset1)
    val offset2: Lens[PreImaging, Offset]            = Focus[PreImaging](_.offset2)
    val offset3: Lens[PreImaging, Offset]            = Focus[PreImaging](_.offset3)
    val offset4: Lens[PreImaging, Offset]            = Focus[PreImaging](_.offset4)
    val exposuresPerOffset: Lens[PreImaging, PosInt] = Focus[PreImaging](_.exposuresPerOffset)
