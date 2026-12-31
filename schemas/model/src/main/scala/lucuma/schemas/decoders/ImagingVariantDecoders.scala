// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.schemas.decoders

import cats.data.NonEmptyList
import cats.syntax.option.*
import eu.timepit.refined.types.numeric.NonNegInt
import eu.timepit.refined.types.numeric.PosInt
import io.circe.ACursor
import io.circe.Decoder
import io.circe.refined.given
import lucuma.core.enums.FixedGridOrder
import lucuma.core.enums.ImagingVariantType
import lucuma.core.enums.OffsetPurpose
import lucuma.core.enums.RandomOffsetShape
import lucuma.core.enums.StepGuideState
import lucuma.core.enums.TelescopeConfigGeneratorType
import lucuma.core.enums.WavelengthOrder
import lucuma.core.geom.OffsetGenerator
import lucuma.core.math.Angle
import lucuma.core.math.Offset
import lucuma.core.model.sequence.imaging.Segment
import lucuma.odb.json.angle.decoder.given
import lucuma.odb.json.offset.decoder.given
import lucuma.odb.json.stepconfig.given
import lucuma.schemas.model.ImagingPattern
import lucuma.schemas.model.ImagingVariant
import lucuma.schemas.model.TelescopeConfigGenerator

import scala.annotation.targetName

trait ImagingVariantDecoders:
  @targetName("TelescopeConfigGeneratorDecoder")
  given Decoder[Option[TelescopeConfigGenerator]] = Decoder.instance: c =>
    if c.value.isNull then Right(none)
    else
      c.downField("generatorType")
        .as[TelescopeConfigGeneratorType]
        .flatMap:
          case TelescopeConfigGeneratorType.NoGenerator => Right(none)
          case TelescopeConfigGeneratorType.Enumerated  =>
            for configs <- c.downField("enumerated")
                             .downField("values")
                             .as[NonEmptyList[lucuma.core.model.sequence.TelescopeConfig]]
            yield TelescopeConfigGenerator.Enumerated(configs).some
          case TelescopeConfigGeneratorType.Random      =>
            val random = c.downField("random")
            for
              size   <- random.downField("size").as[Angle]
              center <- random.downField("center").as[Offset]
              seed   <- random.downField("seed").as[Option[Long]]
              count  <- random.downField("count").as[Option[PosInt]]
              shape  <- random.downField("shape").as[RandomOffsetShape]
            yield TelescopeConfigGenerator
              .FromOffsetGenerator(OffsetGenerator.Random(size, center, shape), seed, count)
              .some
          case TelescopeConfigGeneratorType.Spiral      =>
            val spiral = c.downField("spiral")
            for
              size   <- spiral.downField("size").as[Angle]
              center <- spiral.downField("center").as[Offset]
              seed   <- spiral.downField("seed").as[Option[Long]]
              count  <- spiral.downField("count").as[Option[PosInt]]
            yield TelescopeConfigGenerator
              .FromOffsetGenerator(OffsetGenerator.Spiral(size, center), seed, count)
              .some
          case TelescopeConfigGeneratorType.Uniform     =>
            val uniform = c.downField("uniform")
            for
              cornerA <- uniform.downField("cornerA").as[Offset]
              cornerB <- uniform.downField("cornerB").as[Offset]
              count   <- uniform.downField("count").as[Option[PosInt]]
            yield TelescopeConfigGenerator
              .FromOffsetGenerator(OffsetGenerator.Uniform(cornerA, cornerB), count = count)
              .some
          case TelescopeConfigGeneratorType.FixedGrid   =>
            val fixedGrid: ACursor = c.downField("fixedGrid")
            for
              rows      <- fixedGrid.downField("rows").as[OffsetGenerator.FixedGrid.Size]
              columns   <- fixedGrid.downField("columns").as[OffsetGenerator.FixedGrid.Size]
              stepP     <- fixedGrid.downField("stepP").as[Angle]
              stepQ     <- fixedGrid.downField("stepQ").as[Angle]
              center    <- fixedGrid.downField("center").as[Offset]
              addCenter <- fixedGrid.downField("addCenter").as[Boolean]
              order     <- fixedGrid.downField("order").as[FixedGridOrder]
            yield TelescopeConfigGenerator
              .FromOffsetGenerator(
                OffsetGenerator.FixedGrid(rows, columns, stepP, stepQ, center, addCenter, order)
              )
              .some

  given Decoder[Segment] = Decoder.instance: c =>
    for
      generator <- c.downField("generator").as[NonNegInt]
      purpose   <- c.downField("purpose").as[OffsetPurpose]
      count     <- c.downField("count").as[Option[PosInt]]
      guiding   <- c.downField("guiding").as[Option[StepGuideState]]
      exposures <- c.downField("exposuresPerOffset").as[Option[PosInt]]
    yield Segment(generator.value, purpose, guiding, count, exposures)

  given Decoder[ImagingPattern] = Decoder.instance: c =>
    for
      generators <- c.downField("generators").as[List[Option[TelescopeConfigGenerator]]]
      segments   <- c.downField("segments").as[NonEmptyList[Segment]]
    yield ImagingPattern(generators, segments)

  given Decoder[ImagingVariant] = Decoder.instance: c =>
    c.downField("variantType")
      .as[ImagingVariantType]
      .flatMap:
        case ImagingVariantType.Grouped     =>
          val grouped = c.downField("grouped")
          for
            order              <- grouped.downField("order").as[WavelengthOrder]
            pattern            <- grouped.downField("pattern").as[ImagingPattern]
            roundUp            <- grouped.downField("roundUp").as[Boolean]
            exposuresPerOffset <- grouped.downField("exposuresPerOffset").as[PosInt]
          yield ImagingVariant.Grouped(order, pattern, roundUp, exposuresPerOffset)
        case ImagingVariantType.Interleaved =>
          val interleaved = c.downField("interleaved")
          for
            pattern            <- interleaved.downField("pattern").as[ImagingPattern]
            roundUp            <- interleaved.downField("roundUp").as[Boolean]
            exposuresPerOffset <- interleaved.downField("exposuresPerOffset").as[PosInt]
          yield ImagingVariant.Interleaved(pattern, roundUp, exposuresPerOffset)
        case ImagingVariantType.PreImaging  =>
          val preimaging = c.downField("preImaging")
          for
            offset1            <- preimaging.downField("offset1").as[Offset]
            offset2            <- preimaging.downField("offset2").as[Offset]
            offset3            <- preimaging.downField("offset3").as[Offset]
            offset4            <- preimaging.downField("offset4").as[Offset]
            exposuresPerOffset <- preimaging.downField("exposuresPerOffset").as[PosInt]
          yield ImagingVariant.PreImaging(offset1, offset2, offset3, offset4, exposuresPerOffset)
