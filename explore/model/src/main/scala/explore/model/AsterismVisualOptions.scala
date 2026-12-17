// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.model

import cats.Eq
import cats.derived.*
import cats.syntax.all.*
import eu.timepit.refined.*
import eu.timepit.refined.api.*
import eu.timepit.refined.cats.*
import eu.timepit.refined.numeric.*
import lucuma.core.math.Angle
import lucuma.core.math.Offset
import lucuma.refined.*
import lucuma.ui.aladin.Fov
import lucuma.ui.aladin.ImageSurvey
import monocle.Focus
import monocle.Lens

case class AsterismVisualOptions(
  id:                 Option[Int],
  fovRA:              Angle,
  fovDec:             Angle,
  viewOffset:         Offset,
  saturation:         AsterismVisualOptions.ImageFilterRange,
  brightness:         AsterismVisualOptions.ImageFilterRange,
  imageSurvey:        Option[ImageSurvey] = None,
  imageSurveyDefault: Option[ImageSurvey] = None
) derives Eq:
  // The chosen survey only holds while the default it overrode is still the default
  def surveyFor(default: ImageSurvey): ImageSurvey =
    imageSurvey.filter(_ => imageSurveyDefault.exists(_ === default)).getOrElse(default)

  def withSurvey(chosen: ImageSurvey, default: ImageSurvey): AsterismVisualOptions =
    if chosen === default then copy(imageSurvey = None, imageSurveyDefault = None)
    else copy(imageSurvey = chosen.some, imageSurveyDefault = default.some)

object AsterismVisualOptions:
  type FilterRange      = Interval.Closed[0, 100]
  type ImageFilterRange = Int Refined FilterRange

  val id         = Focus[AsterismVisualOptions](_.id)
  val fovRA      = Focus[AsterismVisualOptions](_.fovRA)
  val fovDec     = Focus[AsterismVisualOptions](_.fovDec)
  val viewOffset = Focus[AsterismVisualOptions](_.viewOffset)
  val saturation = Focus[AsterismVisualOptions](_.saturation)
  val brightness = Focus[AsterismVisualOptions](_.brightness)

  def surveyChanged(a: AsterismVisualOptions, b: AsterismVisualOptions): Boolean =
    a.imageSurvey =!= b.imageSurvey || a.imageSurveyDefault =!= b.imageSurveyDefault

  val Default =
    AsterismVisualOptions(
      None,
      Constants.InitialFov,
      Constants.InitialFov,
      Offset.Zero,
      100.refined,
      100.refined
    )

  // Aladin sets the view from the horizontal axis, so only that one has to clear the floor
  def isUsableFov(fov: Fov): Boolean =
    fov.x.toMicroarcseconds >= Fov.Min.toMicroarcseconds
