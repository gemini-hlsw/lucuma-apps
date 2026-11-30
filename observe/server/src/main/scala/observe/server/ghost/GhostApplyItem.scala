// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package observe.server.ghost

import lucuma.core.util.Enumerated

enum GhostApplyItem(val tag: String, val applyItem: String) derives Enumerated:
  case GhostAdc1             extends GhostApplyItem("GhostAdc1", "ghost:cc:cu:adc1.type")
  case GhostAdc2             extends GhostApplyItem("GhostAdc2", "ghost:cc:cu:adc2.type")
  case GhostFiberAgitator1   extends GhostApplyItem("GhostFiberAgitator1", "ghost:cc:slu:fa1.type")
  case GhostFiberAgitator2   extends GhostApplyItem("GhostFiberAgitator2", "ghost:cc:slu:fa2.type")
  case GhostRedExposureTime  extends GhostApplyItem("GhostRedExposureTime", "ghost:dc:red.duration")
  case GhostRedExposureCount extends GhostApplyItem("GhostRedExposureCount", "ghost:dc:red.repeat")
  case GhostRedBinningRcf    extends GhostApplyItem("GhostRedBinningRcf", "ghost:dc:red.rcf")
  case GhostRedBinningCcf    extends GhostApplyItem("GhostRedBinningCcf", "ghost:dc:red.ccf")
  case GhostRedUnit          extends GhostApplyItem("GhostRedUnit", "ghost:dc:red.unit")
  case GhostRedRequestType
      extends GhostApplyItem("GhostRedRequestType", "ghost:dc:red.request_type")
  case GhostRedRepeat        extends GhostApplyItem("GhostRedRepeat", "ghost:dc:red.repeat")
  case GhostRedReadMode      extends GhostApplyItem("GhostRedReadMode", "ghost:dc:red.read_mode")
  case GhostRedImageType     extends GhostApplyItem("GhostRedImageType", "ghost:dc:red.imagetyp")
  case GhostRedDoDisplay     extends GhostApplyItem("GhostRedDoDisplay", "ghost:dc:red.do_display")
  case GhostRedDoFlush       extends GhostApplyItem("GhostRedDoFlush", "ghost:dc:red.do_flush")
  case GhostRedDoContinuous
      extends GhostApplyItem("GhostRedDoContinous", "ghost:dc:red.do_continuous")
  case GhostRedDoReadout     extends GhostApplyItem("GhostRedDoReadout", "ghost:dc:red.do_readout")
  case GhostRedDoSave        extends GhostApplyItem("GhostRedDoSave", "ghost:dc:red.do_save")
  case GhostRedCcdType       extends GhostApplyItem("GhostRedCcdType", "ghost:dc:red.ccd_type")
  case GhostRedCcdRequestType
      extends GhostApplyItem("GhostRedCcdRequestType", "ghost:dc:red.ccd_request_type")
  case GhostRedDuration      extends GhostApplyItem("GhostRedDuration", "ghost:dc:red.duration")
  case GhostBlueExposureTime
      extends GhostApplyItem("GhostBlueExposureTime", "ghost:dc:blue.duration")
  case GhostBlueExposureCount
      extends GhostApplyItem("GhostBlueExposureCount", "ghost:dc:blue.repeat")
  case GhostBlueBinningRcf   extends GhostApplyItem("GhostBlueBinningRcf", "ghost:dc:blue.rcf")
  case GhostBlueBinningCcf   extends GhostApplyItem("GhostBlueBinningCcf", "ghost:dc:blue.ccf")
  case GhostBlueUnit         extends GhostApplyItem("GhostBlueUnit", "ghost:dc:blue.unit")
  case GhostBlueRequestType
      extends GhostApplyItem("GhostBlueRequestType", "ghost:dc:blue.request_type")
  case GhostBlueRepeat       extends GhostApplyItem("GhostBlueRepeat", "ghost:dc:blue.repeat")
  case GhostBlueReadMode     extends GhostApplyItem("GhostBlueReadMode", "ghost:dc:blue.read_mode")
  case GhostBlueImageType    extends GhostApplyItem("GhostBlueImageType", "ghost:dc:blue.imagetyp")
  case GhostBlueDoDisplay    extends GhostApplyItem("GhostBlueDoDisplay", "ghost:dc:blue.do_display")
  case GhostBlueDoFlush      extends GhostApplyItem("GhostBlueDoFlush", "ghost:dc:blue.do_flush")
  case GhostBlueDoContinuous
      extends GhostApplyItem("GhostBlueDoContinous", "ghost:dc:blue.do_continuous")
  case GhostBlueDoReadout    extends GhostApplyItem("GhostBlueDoReadout", "ghost:dc:blue.do_readout")
  case GhostBlueDoSave       extends GhostApplyItem("GhostBlueDoSave", "ghost:dc:blue.do_save")
  case GhostBlueCcdType      extends GhostApplyItem("GhostBlueCcdType", "ghost:dc:blue.ccd_type")
  case GhostBlueCcdRequestType
      extends GhostApplyItem("GhostBlueCcdRequestType", "ghost:dc:blue.ccd_request_type")
  case GhostBlueDuration     extends GhostApplyItem("GhostBlueDuration", "ghost:dc:blue.duration")
  case GhostIFU1Type         extends GhostApplyItem("GhostIFU1Type", "ghost:cc:cu:ifu1.type")
  case GhostIFU1X            extends GhostApplyItem("GhostIFU1X", "ghost:cc:cu:ifu1.fpx")
  case GhostIFU1Y            extends GhostApplyItem("GhostIFU1Y", "ghost:cc:cu:ifu1.fpy")
  case GhostIFU1MoveMode     extends GhostApplyItem("GhostIFU1MoveMode", "ghost:cc:cu:ifu1.move_mode")
  case GhostIFU2Type         extends GhostApplyItem("GhostIFU2Type", "ghost:cc:cu:ifu2.type")
  case GhostIFU2X            extends GhostApplyItem("GhostIFU2X", "ghost:cc:cu:ifu2.fpx")
  case GhostIFU2Y            extends GhostApplyItem("GhostIFU2Y", "ghost:cc:cu:ifu2.fpy")
  case GhostIFU2MoveMode     extends GhostApplyItem("GhostIFU2MoveMode", "ghost:cc:cu:ifu2.move_mode")
  case GhostIFU1Target       extends GhostApplyItem("GhostIFU1Target", "ghost:cc:cu:ifu1.target")
  case GhostIFU2Target       extends GhostApplyItem("GhostIFU2Target", "ghost:cc:cu:ifu2.target")
  case GhostIFU1Bundle       extends GhostApplyItem("GhostIFU1Bundle", "ghost:cc:cu:ifu1.bundle")
  case GhostIFU2Bundle       extends GhostApplyItem("GhostIFU2Bundle", "ghost:cc:cu:ifu2.bundle")
  case GhostSRIFU1CoordsRADeg
      extends GhostApplyItem("GhostSRIFU1CoordsRADeg", "ghost:cc:cu:ifu1.ra")
  case GhostSRIFU1CoordsDecDeg
      extends GhostApplyItem("GhostSRIFU1CoordsDecDeg", "ghost:cc:cu:ifu1.dec")
  case GhostSRIFU2CoordsRADeg
      extends GhostApplyItem("GhostSRIFU2CoordsRADeg", "ghost:cc:cu:ifu2.ra")
  case GhostSRIFU2CoordsDecDeg
      extends GhostApplyItem("GhostSRIFU2CoordsDecDeg", "ghost:cc:cu:ifu2.dec")
  case GhostHRIFU1CoordsRADeg
      extends GhostApplyItem("GhostHRIFU1CoordsRADeg", "ghost:cc:cu:ifu1.ra")
  case GhostHRIFU1CoordsDecDeg
      extends GhostApplyItem("GhostHRIFU1CoordsDecDeg", "ghost:cc:cu:ifu1.dec")
  case GhostHRIFU2CoordsRADeg
      extends GhostApplyItem("GhostHRIFU2CoordsRADeg", "ghost:cc:cu:ifu2.ra")
  case GhostHRIFU2CoordsDecDeg
      extends GhostApplyItem("GhostHRIFU2CoordsDecDeg", "ghost:cc:cu:ifu2.dec")
  case GhostUserTarget1Name
      extends GhostApplyItem("GhostUserTarget1Name", "ghost:cc:cu:targets.target1_name")
  case GhostUserTarget1CoordsRADeg
      extends GhostApplyItem("GhostUserTarget1CoordsRADeg", "ghost:cc:cu:targets.target1_ra")
  case GhostUserTarget1CoordsDecDeg
      extends GhostApplyItem("GhostUserTarget1CoordsDecDeg", "ghost:cc:cu:targets.target1_dec")
  case GhostUserTarget2Name
      extends GhostApplyItem("GhostUserTarget2Name", "ghost:cc:cu:targets.target2_name")
  case GhostUserTarget2CoordsRADeg
      extends GhostApplyItem("GhostUserTarget2CoordsRADeg", "ghost:cc:cu:targets.target2_ra")
  case GhostUserTarget2CoordsDecDeg
      extends GhostApplyItem("GhostUserTarget2CoordsDecDeg", "ghost:cc:cu:targets.target2_dec")
  case GhostUserTarget3Name
      extends GhostApplyItem("GhostUserTarget3Name", "ghost:cc:cu:targets.target3_name")
  case GhostUserTarget3CoordsRADeg
      extends GhostApplyItem("GhostUserTarget3CoordsRADeg", "ghost:cc:cu:targets.target3_ra")
  case GhostUserTarget3CoordsDecDeg
      extends GhostApplyItem("GhostUserTarget3CoordsDecDeg", "ghost:cc:cu:targets.target3_dec")
  case GhostUserTarget4Name
      extends GhostApplyItem("GhostUserTarget4Name", "ghost:cc:cu:targets.target4_name")
  case GhostUserTarget4CoordsRADeg
      extends GhostApplyItem("GhostUserTarget4CoordsRADeg", "ghost:cc:cu:targets.target4_ra")
  case GhostUserTarget4CoordsDecDeg
      extends GhostApplyItem("GhostUserTarget4CoordsDecDeg", "ghost:cc:cu:targets.target4_dec")
  case GhostUserTarget5Name
      extends GhostApplyItem("GhostUserTarget5Name", "ghost:cc:cu:targets.target5_name")
  case GhostUserTarget5CoordsRADeg
      extends GhostApplyItem("GhostUserTarget5CoordsRADeg", "ghost:cc:cu:targets.target5_ra")
  case GhostUserTarget5CoordsDecDeg
      extends GhostApplyItem("GhostUserTarget5CoordsDecDeg", "ghost:cc:cu:targets.target5_dec")
  case GhostUserTarget6Name
      extends GhostApplyItem("GhostUserTarget6Name", "ghost:cc:cu:targets.target6_name")
  case GhostUserTarget6CoordsRADeg
      extends GhostApplyItem("GhostUserTarget6CoordsRADeg", "ghost:cc:cu:targets.target6_ra")
  case GhostUserTarget6CoordsDecDeg
      extends GhostApplyItem("GhostUserTarget6CoordsDecDeg", "ghost:cc:cu:targets.target6_dec")
  case GhostUserTarget7Name
      extends GhostApplyItem("GhostUserTarget7Name", "ghost:cc:cu:targets.target7_name")
  case GhostUserTarget7CoordsRADeg
      extends GhostApplyItem("GhostUserTarget7CoordsRADeg", "ghost:cc:cu:targets.target7_ra")
  case GhostUserTarget7CoordsDecDeg
      extends GhostApplyItem("GhostUserTarget7CoordsDecDeg", "ghost:cc:cu:targets.target7_dec")
  case GhostUserTarget8Name
      extends GhostApplyItem("GhostUserTarget8Name", "ghost:cc:cu:targets.target8_name")
  case GhostUserTarget8CoordsRADeg
      extends GhostApplyItem("GhostUserTarget8CoordsRADeg", "ghost:cc:cu:targets.target8_ra")
  case GhostUserTarget8CoordsDecDeg
      extends GhostApplyItem("GhostUserTarget8CoordsDecDeg", "ghost:cc:cu:targets.target8_dec")
  case GhostUserTargetCount
      extends GhostApplyItem("GhostUserTargetCount", "ghost:cc:cu:targets.targets.n_targets")
  case GhostSVCcdRequestType
      extends GhostApplyItem("GhostSVCcdRequestType", "ghost:dc:sv.ccd_request_type")
  case GhostSVRequestType    extends GhostApplyItem("GhostSVRequestType", "ghost:dc:sv.request_type")
  case GhostSVRepeat         extends GhostApplyItem("GhostSVRepeat", "ghost:dc:sv.repeat")
  case GhostSVRunNumber      extends GhostApplyItem("GhostSVRunNumber", "ghost:dc:sv.run_number")
  case GhostSVDuration       extends GhostApplyItem("GhostSVDuration", "ghost:dc:sv.duration")
  case GhostSVUnit           extends GhostApplyItem("GhostSVUnit", "ghost:dc:sv.unit")
  case GhostSVDoSave         extends GhostApplyItem("GhostSVDoSave", "ghost:dc:sv.do_save")
  case GhostSVDoDisplay      extends GhostApplyItem("GhostSVDoDisplay", "ghost:dc:sv.do_display")
  case GhostSVRcf            extends GhostApplyItem("GhostSVRcf", "ghost:dc:sv.rcf")
  case GhostSVCcf            extends GhostApplyItem("GhostSVCcf", "ghost:dc:sv.ccf")
  case GhostSVImageType      extends GhostApplyItem("GhostSVImageType", "ghost:dc:sv.imagetyp")
  case GhostSVNRegions       extends GhostApplyItem("GhostSVNRegions", "ghost:dc:sv.nregions")
  case GhostSVXO             extends GhostApplyItem("GhostSVXO", "ghost:dc:sv.xo")
  case GhostSVYO             extends GhostApplyItem("GhostSVYO", "ghost:dc:sv.yo")
  case GhostSVWidth          extends GhostApplyItem("GhostSVWidth", "ghost:dc:sv.width")
  case GhostSVHeigth         extends GhostApplyItem("GhostSVHeight", "ghost:dc:sv.height")
  case GhostSVIFU1BlueThreshold
      extends GhostApplyItem("GhostSVIFU1BlueThreshold", "ghost:dc:sv.ifu1bluethreshold")
  case GhostSVIFU1BlueThresholdEnabled
      extends GhostApplyItem("GhostSVIFU1BlueThresholdEnabled",
                             "ghost:dc:sv.ifu1bluethreshold_enabled"
      )
  case GhostSVIFU1RedThreshold
      extends GhostApplyItem("GhostSVIFU1RedThreshold", "ghost:dc:sv.ifu1redthreshold")
  case GhostSVIFU1RedThresholdEnabled
      extends GhostApplyItem("GhostSVIFU1RedThresholdEnabled",
                             "ghost:dc:sv.ifu1redthreshold_enabled"
      )
  case GhostSVIFU2BlueThreshold
      extends GhostApplyItem("GhostSVIFU2BlueThreshold", "ghost:dc:sv.ifu2bluethreshold")
  case GhostSVIFU2BlueThresholdEnabled
      extends GhostApplyItem("GhostSVIFU2BlueThresholdEnabled",
                             "ghost:dc:sv.ifu2bluethreshold_enabled"
      )
  case GhostSVIFU2RedThreshold
      extends GhostApplyItem("GhostSVIFU2RedThreshold", "ghost:dc:sv.ifu2redthreshold")
  case GhostSVIFU2RedThresholdEnabled
      extends GhostApplyItem("GhostSVIFU2RedThresholdEnabled",
                             "ghost:dc:sv.ifu2redthreshold_enabled"
      )
  case GhostSVHIBlueThreshold
      extends GhostApplyItem("GhostSVHIBlueThreshold", "ghost:dc:sv.hibluethreshold")
  case GhostSVHIBlueThresholdEnabled
      extends GhostApplyItem("GhostSVHIBlueThresholdEnabled", "ghost:dc:sv.hibluethreshold_enabled")
  case GhostSVHIRedThreshold
      extends GhostApplyItem("GhostSVHIRedThreshold", "ghost:dc:sv.hiredthreshold")
  case GhostSVHIRedThresholdEnabled
      extends GhostApplyItem("GhostSVHIRedThresholdEnabled", "ghost:dc:sv.hiredthreshold_enabled")
  case GhostSVZeroAccumulatedFlux
      extends GhostApplyItem("GhostSVZeroAccumulatedFlux", "ghost:dc:sv.zero_accumulated_flux")
  case GhostSVDoContinuous
      extends GhostApplyItem("GhostSVDoContinuous", "ghost:dc:sv.do_continuous")
  case GhostAGCcdRequestType
      extends GhostApplyItem("GhostAGCcdRequestType", "ghost:dc:ag.ccd_request_type")
  case GhostAGRequestType    extends GhostApplyItem("GhostAGRequestType", "ghost:dc:ag.request_type")
  case GhostAGRepeat         extends GhostApplyItem("GhostAGRepeat", "ghost:dc:ag.repeat")
  case GhostAGDuration       extends GhostApplyItem("GhostAGDuration", "ghost:dc:ag.duration")
  case GhostAGUnit           extends GhostApplyItem("GhostAGUnit", "ghost:dc:ag.unit")
  case GhostAGDoSave         extends GhostApplyItem("GhostAGDoSave", "ghost:dc:ag.do_save")
  case GhostAGDoDisplay      extends GhostApplyItem("GhostAGDoDisplay", "ghost:dc:ag.do_display")
  case GhostAGRcf            extends GhostApplyItem("GhostAGRcf", "ghost:dc:ag.rcf")
  case GhostAGCcf            extends GhostApplyItem("GhostAGCcf", "ghost:dc:ag.ccf")
  case GhostAGXO             extends GhostApplyItem("GhostAGXO", "ghost:dc:ag.xo")
  case GhostAGYO             extends GhostApplyItem("GhostAGYO", "ghost:dc:ag.yo")
  case GhostAGWidth          extends GhostApplyItem("GhostAGWidth", "ghost:dc:ag.width")
  case GhostAGHeigth         extends GhostApplyItem("GhostAGHeight", "ghost:dc:ag.height")
  case GhostAGEnableGuide    extends GhostApplyItem("GhostAGEnableGuide", "ghost:dc:ag.enable_guide")
  case GhostAGBackground     extends GhostApplyItem("GhostAGBackground", "ghost:dc:ag.background")
  case GhostAGSimulateFlux
      extends GhostApplyItem("GhostAGSimulateFlux", "ghost:dc:ag.simulate_flux")
  case GhostAGDoContinuous
      extends GhostApplyItem("GhostAGDoContinuous", "ghost:dc:ag.do_continuous")
  case GhostThXeLamp         extends GhostApplyItem("GhostThXeLamp", "ghost:cc:slu:ins.hclPowerCtl")
  case GhostSlitMaskPositioner
      extends GhostApplyItem("GhostSlitMaskPositioner", "ghost:cc:slu:smp.position")
  case GhostSlitMaskPositionerType
      extends GhostApplyItem("GhostSlitMaskPositionerType", "ghost:cc:slu:smp.type")
  case GhostBFocusType       extends GhostApplyItem("GhostBFocusType", "ghost:cc:spe:bFocus.type")
  case GhostRFocusType       extends GhostApplyItem("GhostRFocusType", "ghost:cc:spe:rFocus.type")
  case GhostCalibrationFilterWheel
      extends GhostApplyItem("GhostCalibrationFilterWheel", "ghost:cc:slu:cfwCO.position")
  case GhostCalibrationFilterDemand
      extends GhostApplyItem("GhostCalibrationFilterDemand", "ghost:cc:slu:cfw.type")
  case GhostIFU1GuideType
      extends GhostApplyItem("GhostIFU1GuideType", "ghost:cc:cu:ifu1.guide_type")
  case GhostIFU2GuideType
      extends GhostApplyItem("GhostIFU2GuideType", "ghost:cc:cu:ifu2.guide_type")
