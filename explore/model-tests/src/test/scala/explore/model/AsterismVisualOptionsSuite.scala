// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.model

import cats.syntax.all.*
import lucuma.ui.aladin.ImageSurvey.*

class AsterismVisualOptionsSuite extends munit.FunSuite:
  private val opts = AsterismVisualOptions.Default

  test("no choice uses the default"):
    assertEquals(opts.surveyFor(DSS), DSS)
    assertEquals(opts.surveyFor(TWOMASS), TWOMASS)

  test("a choice holds while its default holds"):
    assertEquals(opts.withSurvey(TWOMASS, DSS).surveyFor(DSS), TWOMASS)

  test("a choice is ignored, not dropped, once the default flips"):
    val chosen = opts.withSurvey(DSS, TWOMASS)
    assertEquals(chosen.surveyFor(DSS), DSS)
    assertEquals(chosen.imageSurvey, DSS.some)

  test("picking the default clears the choice"):
    val cleared = opts.withSurvey(TWOMASS, DSS).withSurvey(DSS, DSS)
    assertEquals((cleared.imageSurvey, cleared.imageSurveyDefault), (None, None))
