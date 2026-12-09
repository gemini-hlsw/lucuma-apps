// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package observe.server.scorpio

import lucuma.core.util.Enumerated

enum ScorpioApplyItem(val tag: String, val applyItem: String) derives Enumerated:
  // Scorpio reports each item under the same name it is applied with
  val statusItem: String = applyItem

  case ArrayEnabled   extends ScorpioApplyItem("ArrayEnabled", "SCO:CC:FP.arrayEnabled")
  case SlitArray      extends ScorpioApplyItem("SlitArray", "SCO:CC:FP.slitArray")
  case ObsMode        extends ScorpioApplyItem("ObsMode", "SCO:DC.obsMode")
  case ObsStrategy    extends ScorpioApplyItem("ObsStrategy", "SCO:DC.obsStrategy")
  case NAbbaSequences extends ScorpioApplyItem("NAbbaSequences", "SCO:DC.nABBAsequences")
  case VisGrEnabled   extends ScorpioApplyItem("VisGrEnabled", "SCO:DC:VIS_gr.enabled")
  case VisGrIntTime   extends ScorpioApplyItem("VisGrIntTime", "SCO:DC:VIS_gr.intTime")
  case VisGrIntegrationCount
      extends ScorpioApplyItem("VisGrIntegrationCount", "SCO:DC:VIS_gr.integrationCount")
  case VisZiEnabled   extends ScorpioApplyItem("VisZiEnabled", "SCO:DC:VIS_zi.enabled")
  case VisZiIntTime   extends ScorpioApplyItem("VisZiIntTime", "SCO:DC:VIS_zi.intTime")
  case VisZiIntegrationCount
      extends ScorpioApplyItem("VisZiIntegrationCount", "SCO:DC:VIS_zi.integrationCount")
