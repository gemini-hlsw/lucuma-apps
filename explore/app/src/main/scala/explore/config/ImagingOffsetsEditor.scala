// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.config

import cats.data.NonEmptyList
import cats.syntax.all.*
import crystal.react.View
import eu.timepit.refined.cats.given
import eu.timepit.refined.types.numeric.NonNegInt
import eu.timepit.refined.types.numeric.PosInt
import eu.timepit.refined.types.string.NonEmptyString
import explore.components.HelpIcon
import explore.config.offsets.TelescopeConfigEditorStyles
import explore.config.offsets.TelescopeConfigGeneratorEditor
import explore.model.inputCodecs
import japgolly.scalajs.react.*
import japgolly.scalajs.react.vdom.html_<^.*
import lucuma.core.model.sequence.TelescopeConfig
import lucuma.react.common.ReactFnComponent
import lucuma.react.common.ReactFnProps
import lucuma.refined.*
import lucuma.schemas.model.TelescopeConfigGenerator
import lucuma.ui.primereact.*
import lucuma.ui.primereact.given
import monocle.Iso
import monocle.Lens
import monocle.Prism

/**
 * Science offsets, sky count and sky offsets of an imaging mode. Views on these must be patched
 * with [[ImagingOffsetsEditor.skyOffsetModifier]] so the sky offsets follow the sky count.
 */
final case class ImagingOffsetsEditor(
  offsets:            View[Option[TelescopeConfigGenerator]],
  skyCount:           View[NonNegInt],
  skyOffsets:         View[Option[TelescopeConfigGenerator]],
  exposuresPerOffset: Option[View[PosInt]],
  readonly:           Boolean,
  labelExtra:         VdomNode = EmptyVdom
) extends ReactFnProps(ImagingOffsetsEditor)

object ImagingOffsetsEditor
    extends ReactFnComponent[ImagingOffsetsEditor](props =>
      React.Fragment(
        TelescopeConfigGeneratorEditor(
          id = "grouped-offsets".refined,
          label = React.Fragment(
            "Offsets",
            HelpIcon("configuration/imaging/offsets.md".refined),
            props.labelExtra
          ),
          value = props.offsets,
          showCenter = false,
          readonly = props.readonly
        ),
        props.exposuresPerOffset.map: epo =>
          ImagingOffsetsEditor.exposuresPerOffsetInput(
            "exposures-per-offset".refined,
            epo,
            props.readonly
          ),
        <.hr(TelescopeConfigEditorStyles.Separator),
        FormInputTextView(
          id = "grouped-sky-count".refined,
          label = React.Fragment(
            "Sky Offset Count",
            HelpIcon("configuration/imaging/sky-offset.md".refined)
          ),
          value = props.skyCount,
          codec = inputCodecs.NonNegativeInt,
          placeholder = "0",
          disabled = props.readonly
        ),
        TelescopeConfigGeneratorEditor(
          id = "grouped-sky-offsets".refined,
          label = "Sky Offsets",
          value = props.skyOffsets,
          showCenter = true,
          readonly = props.readonly || props.skyCount.get.value === 0,
          maxExplicit = props.skyCount.get.value.toInt * 2
        )
      )
    ):
  private val enumeratedValues
    : Prism[Option[TelescopeConfigGenerator], NonEmptyList[TelescopeConfig]] =
    Iso.id.some
      .andThen(TelescopeConfigGenerator.enumerated)
      .andThen(TelescopeConfigGenerator.Enumerated.values)

  /** Keeps the sky offsets in step with the sky count, for use with `View.withModPatch`. */
  def skyOffsetModifier[A](
    skyCountLens:  Lens[A, NonNegInt],
    skyOffsetLens: Lens[A, Option[TelescopeConfigGenerator]]
  ): (A, A) => A = (oldValue, newValue) =>
    val oldCount                                 = skyCountLens.get(oldValue)
    val newCount                                 = skyCountLens.get(newValue)
    val newTcg: Option[TelescopeConfigGenerator] = skyOffsetLens.get(newValue)
    val oldTcg: Option[TelescopeConfigGenerator] = skyOffsetLens.get(oldValue)

    if newTcg.isEmpty && oldTcg.isDefined && newCount.value =!= 0 then
      // has been changed to No Offsets
      skyCountLens.replace(0.refined)(newValue)
    else if newCount === oldCount then newValue
    else if newCount.value === 0 then skyOffsetLens.replace(none)(newValue)
    else if oldCount.value === 0 then
      val updatedTcg =
        TelescopeConfigGenerator
          .Enumerated(NonEmptyList.one(TelescopeConfig.Default))
      skyOffsetLens.replace(updatedTcg.some)(newValue)
    else // truncate the list of explicit values if needed
      val updatedTcg = enumeratedValues.modify(nel =>
        NonEmptyList
          .fromList:
            nel.take(newCount.value.toInt * 2)
          .getOrElse(NonEmptyList.one(TelescopeConfig.Default))
      )(newTcg)
      skyOffsetLens.replace(updatedTcg)(newValue)

  def exposuresPerOffsetInput(
    id:                 NonEmptyString,
    exposuresPerOffset: View[PosInt],
    readonly:           Boolean
  ): VdomElement =
    FormInputTextView(
      id = id,
      label = React.Fragment(
        "Exposures per Offset",
        HelpIcon("configuration/imaging/exposures-per-offset.md".refined)
      ),
      value = exposuresPerOffset,
      codec = inputCodecs.PositiveInt,
      placeholder = "1",
      disabled = readonly
    )
