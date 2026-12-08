// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.schemas.odb

import clue.GraphQLSubquery
import clue.annotation.GraphQLType
import lucuma.schemas.ObservationDB
import lucuma.schemas.model.ObservingMode

// Each instrument-mode view is gated behind an `@include(if:)` directive, so a caller selects
// only the mode it needs. `mode` is always selected: a caller removing the observing mode turns
// off every flag, and an empty selection set on the non-leaf `observingMode` field is a server
// error.
@GraphQLType("ObservingMode")
object ObservingModeByTypeSubquery extends GraphQLSubquery.Typed[ObservationDB, ObservingMode]:
  type VariableDefs =
    "($includeGmosNorthIfu: Boolean!, $includeGmosSouthIfu: Boolean!, $includeGmosNorthLongSlit: Boolean!, $includeGmosSouthLongSlit: Boolean!, $includeGmosNorthImaging: Boolean!, $includeGmosSouthImaging: Boolean!, $includeGmosNorthMos: Boolean!, $includeGmosSouthMos: Boolean!, $includeFlamingos2LongSlit: Boolean!, $includeFlamingos2Mos: Boolean!, $includeFlamingos2Imaging: Boolean!, $includeGnirsLongSlit: Boolean!, $includeGnirsIfu: Boolean!, $includeGnirsImaging: Boolean!, $includeIgrins2LongSlit: Boolean!, $includeGhostIfu: Boolean!, $includeScorpioLongSlit: Boolean!, $includeScorpioImaging: Boolean!, $includeVisitor: Boolean!, $includeExchange: Boolean!, $includeDaytimeCalibration: Boolean!)"

  override val subquery = gql"""
        {
          mode
          gmosNorthLongSlit @include(if: $$includeGmosNorthLongSlit) {
            initialGrating
            initialFilter
            initialFpu
            initialCentralWavelength $WavelengthSubquery
            grating
            filter
            fpu
            centralWavelength $WavelengthSubquery
            defaultXBin
            explicitXBin
            defaultYBin
            explicitYBin
            defaultAmpReadMode
            explicitAmpReadMode
            defaultAmpGain
            explicitAmpGain
            defaultRoi
            explicitRoi
            defaultWavelengthDithers $WavelengthDitherSubquery
            explicitWavelengthDithers $WavelengthDitherSubquery
            defaultTelescopeConfigs $SlitTelescopeConfigsSubquery
            explicitTelescopeConfigs $SlitTelescopeConfigsSubquery
            exposureTimeMode $ExposureTimeModeSubquery
            acquisition {
              defaultFilter
              explicitFilter
              defaultRoi
              explicitRoi
              exposureTimeMode $ExposureTimeModeSubquery
            }
            nodAndShuffle {
              defaultTelescopeConfigA $TelescopeConfigSpecSubquery
              explicitTelescopeConfigA $TelescopeConfigSpecSubquery
              defaultTelescopeConfigB $TelescopeConfigSpecSubquery
              explicitTelescopeConfigB $TelescopeConfigSpecSubquery
              defaultUseElectronicOffsetting
              explicitUseElectronicOffsetting
              defaultShuffleOffset
              explicitShuffleOffset
              defaultTimePerPosition $TimeSpanSubquery
              explicitTimePerPosition $TimeSpanSubquery
              timePerPosition $TimeSpanSubquery
              defaultShuffleCycles
              explicitShuffleCycles
            }
          }
          gmosSouthLongSlit @include(if: $$includeGmosSouthLongSlit) {
            initialGrating
            initialFilter
            initialFpu
            initialCentralWavelength $WavelengthSubquery
            grating
            filter
            fpu
            centralWavelength $WavelengthSubquery
            defaultXBin
            explicitXBin
            defaultYBin
            explicitYBin
            defaultAmpReadMode
            explicitAmpReadMode
            defaultAmpGain
            explicitAmpGain
            defaultRoi
            explicitRoi
            defaultWavelengthDithers $WavelengthDitherSubquery
            explicitWavelengthDithers $WavelengthDitherSubquery
            defaultTelescopeConfigs $SlitTelescopeConfigsSubquery
            explicitTelescopeConfigs $SlitTelescopeConfigsSubquery
            exposureTimeMode $ExposureTimeModeSubquery
            acquisition {
              defaultFilter
              explicitFilter
              defaultRoi
              explicitRoi
              exposureTimeMode $ExposureTimeModeSubquery
            }
            nodAndShuffle {
              defaultTelescopeConfigA $TelescopeConfigSpecSubquery
              explicitTelescopeConfigA $TelescopeConfigSpecSubquery
              defaultTelescopeConfigB $TelescopeConfigSpecSubquery
              explicitTelescopeConfigB $TelescopeConfigSpecSubquery
              defaultUseElectronicOffsetting
              explicitUseElectronicOffsetting
              defaultShuffleOffset
              explicitShuffleOffset
              defaultTimePerPosition $TimeSpanSubquery
              explicitTimePerPosition $TimeSpanSubquery
              timePerPosition $TimeSpanSubquery
              defaultShuffleCycles
              explicitShuffleCycles
            }
          }
          gmosNorthMos @include(if: $$includeGmosNorthMos) {
            initialGrating
            initialFilter
            initialSlitWidth
            initialCentralWavelength $WavelengthSubquery
            grating
            filter
            customMask {
              attachmentId
              slitWidth
            }
            centralWavelength $WavelengthSubquery
            acquisitionType
            defaultXBin
            explicitXBin
            defaultYBin
            explicitYBin
            defaultAmpReadMode
            explicitAmpReadMode
            defaultAmpGain
            explicitAmpGain
            defaultRoi
            explicitRoi
            defaultWavelengthDithers $WavelengthDitherSubquery
            explicitWavelengthDithers $WavelengthDitherSubquery
            defaultTelescopeConfigs $TelescopeConfigSpecSubquery
            explicitTelescopeConfigs $TelescopeConfigSpecSubquery
            exposureTimeMode $ExposureTimeModeSubquery
            acquisition {
              defaultFilter
              explicitFilter
              exposureTimeMode $ExposureTimeModeSubquery
            }
          }
          gmosSouthMos @include(if: $$includeGmosSouthMos) {
            initialGrating
            initialFilter
            initialSlitWidth
            initialCentralWavelength $WavelengthSubquery
            grating
            filter
            customMask {
              attachmentId
              slitWidth
            }
            centralWavelength $WavelengthSubquery
            acquisitionType
            defaultXBin
            explicitXBin
            defaultYBin
            explicitYBin
            defaultAmpReadMode
            explicitAmpReadMode
            defaultAmpGain
            explicitAmpGain
            defaultRoi
            explicitRoi
            defaultWavelengthDithers $WavelengthDitherSubquery
            explicitWavelengthDithers $WavelengthDitherSubquery
            defaultTelescopeConfigs $TelescopeConfigSpecSubquery
            explicitTelescopeConfigs $TelescopeConfigSpecSubquery
            exposureTimeMode $ExposureTimeModeSubquery
            acquisition {
              defaultFilter
              explicitFilter
              exposureTimeMode $ExposureTimeModeSubquery
            }
          }
          gmosNorthIfu @include(if: $$includeGmosNorthIfu) {
            initialGrating
            initialFilter
            initialFpu
            initialCentralWavelength $WavelengthSubquery
            grating
            filter
            fpu
            centralWavelength $WavelengthSubquery
            defaultIfuAnalysis $GmosIfuAnalysisSubquery
            explicitIfuAnalysis $GmosIfuAnalysisSubquery
            defaultXBin
            explicitXBin
            defaultYBin
            explicitYBin
            defaultAmpReadMode
            explicitAmpReadMode
            defaultAmpGain
            explicitAmpGain
            defaultRoi
            explicitRoi
            defaultWavelengthDithers $WavelengthDitherSubquery
            explicitWavelengthDithers $WavelengthDitherSubquery
            defaultTelescopeConfigs $TelescopeConfigSpecSubquery
            explicitTelescopeConfigs $TelescopeConfigSpecSubquery
            exposureTimeMode $ExposureTimeModeSubquery
            acquisition {
              defaultFilter
              explicitFilter
              defaultRoi
              explicitRoi
              exposureTimeMode $ExposureTimeModeSubquery
            }
          }
          gmosSouthIfu @include(if: $$includeGmosSouthIfu) {
            initialGrating
            initialFilter
            initialFpu
            initialCentralWavelength $WavelengthSubquery
            grating
            filter
            fpu
            centralWavelength $WavelengthSubquery
            defaultIfuAnalysis $GmosIfuAnalysisSubquery
            explicitIfuAnalysis $GmosIfuAnalysisSubquery
            defaultXBin
            explicitXBin
            defaultYBin
            explicitYBin
            defaultAmpReadMode
            explicitAmpReadMode
            defaultAmpGain
            explicitAmpGain
            defaultRoi
            explicitRoi
            defaultWavelengthDithers $WavelengthDitherSubquery
            explicitWavelengthDithers $WavelengthDitherSubquery
            defaultTelescopeConfigs $TelescopeConfigSpecSubquery
            explicitTelescopeConfigs $TelescopeConfigSpecSubquery
            exposureTimeMode $ExposureTimeModeSubquery
            acquisition {
              defaultFilter
              explicitFilter
              defaultRoi
              explicitRoi
              exposureTimeMode $ExposureTimeModeSubquery
            }
          }
          gmosNorthImaging @include(if: $$includeGmosNorthImaging) {
            variant $ImagingVariantSubquery
            initialFilters {
              filter
              exposureTimeMode $ExposureTimeModeSubquery
            }
            filters {
              filter
              exposureTimeMode $ExposureTimeModeSubquery
            }
            defaultBin
            explicitBin
            defaultAmpReadMode
            explicitAmpReadMode
            defaultAmpGain
            explicitAmpGain
            defaultRoi
            explicitRoi
          }
          gmosSouthImaging @include(if: $$includeGmosSouthImaging) {
            variant $ImagingVariantSubquery
            initialFilters {
              filter
              exposureTimeMode $ExposureTimeModeSubquery
            }
            filters {
              filter
              exposureTimeMode $ExposureTimeModeSubquery
            }
            defaultBin
            explicitBin
            defaultAmpReadMode
            explicitAmpReadMode
            defaultAmpGain
            explicitAmpGain
            defaultRoi
            explicitRoi
          }
          flamingos2Imaging @include(if: $$includeFlamingos2Imaging) {
            initialFilters {
              filter
              exposureTimeMode $ExposureTimeModeSubquery
            }
            filters {
              filter
              exposureTimeMode $ExposureTimeModeSubquery
            }
            defaultReadMode
            explicitReadMode
            defaultReads
            explicitReads
            defaultDecker
            explicitDecker
            defaultReadoutMode
            explicitReadoutMode
            variant $ImagingVariantSubquery
          }
          flamingos2LongSlit @include(if: $$includeFlamingos2LongSlit) {
            initialDisperser
            initialFilter
            initialFpu
            disperser
            filter
            fpu
            explicitReadMode
            explicitReads
            defaultDecker
            explicitDecker
            defaultReadoutMode
            explicitReadoutMode
            defaultTelescopeConfigs $SlitTelescopeConfigsSubquery
            explicitTelescopeConfigs $SlitTelescopeConfigsSubquery
            exposureTimeMode $ExposureTimeModeSubquery
            telluricType {
              tag
              starTypes
              count
            }
            acquisition {
              defaultFilter
              explicitFilter
              exposureTimeMode $ExposureTimeModeSubquery
              explicitAcquisitionType
              skyOffset $OffsetSubquery
            }
          }
          flamingos2Mos @include(if: $$includeFlamingos2Mos) {
            initialDisperser
            initialFilter
            initialSlitWidth
            disperser
            filter
            customMask {
              attachmentId
              slitWidth
            }
            explicitReadMode
            explicitReads
            defaultDecker
            explicitDecker
            defaultReadoutMode
            explicitReadoutMode
            defaultTelescopeConfigs $SlitTelescopeConfigsSubquery
            explicitTelescopeConfigs $SlitTelescopeConfigsSubquery
            exposureTimeMode $ExposureTimeModeSubquery
            telluricType {
              tag
              starTypes
              count
            }
            acquisition {
              defaultFilter
              explicitFilter
              exposureTimeMode $ExposureTimeModeSubquery
              explicitAcquisitionType
              skyOffset $OffsetSubquery
            }
          }
          igrins2LongSlit @include(if: $$includeIgrins2LongSlit) {
            exposureTimeMode $ExposureTimeModeSubquery
            svc {
              defaultExposure $TimeSpanSubquery
              explicitExposure $TimeSpanSubquery
              defaultTelescopeConfigs $TelescopeConfigSpecSubquery
              explicitTelescopeConfigs $TelescopeConfigSpecSubquery
            }
            defaultTelescopeConfigs $SlitTelescopeConfigsSubquery
            explicitTelescopeConfigs $SlitTelescopeConfigsSubquery
            telluricType {
              tag
              starTypes
              count
            }
          }
          gnirsImaging @include(if: $$includeGnirsImaging) {
            initialFilters {
              filter
              exposureTimeMode $ExposureTimeModeSubquery
              coadds
            }
            filters {
              filter
              exposureTimeMode $ExposureTimeModeSubquery
              coadds
            }
            camera
            explicitReadMode
            defaultWellDepth
            explicitWellDepth
            variant $ImagingVariantSubquery
            acquisition {
              explicitAcquisitionType
              explicitFilter
              skyOffset $OffsetSubquery
              exposureTimeMode $ExposureTimeModeSubquery
              explicitExposureTimeMode $ExposureTimeModeSubquery
              coadds
            }
          }
          gnirsLongSlit @include(if: $$includeGnirsLongSlit) {
            initialGrating
            initialFilter
            initialPrism
            initialCamera
            grating
            filter
            fpu
            initialFpu
            defaultTelescopeConfigs $SlitTelescopeConfigsSubquery
            explicitTelescopeConfigs $SlitTelescopeConfigsSubquery
            prism
            camera
            centralWavelengths {
              centralWavelength $WavelengthSubquery
              exposureTimeMode $ExposureTimeModeSubquery
              coadds
            }
            initialCentralWavelengths {
              centralWavelength $WavelengthSubquery
              exposureTimeMode $ExposureTimeModeSubquery
              coadds
            }
            defaultDecker
            explicitDecker
            explicitReadMode
            defaultWellDepth
            explicitWellDepth
            explicitFocusMotorSteps
            telluricType {
              tag
              starTypes
              count
            }
            acquisition {
              explicitAcquisitionType
              explicitFilter
              skyOffset $OffsetSubquery
              exposureTimeMode $ExposureTimeModeSubquery
              explicitExposureTimeMode $ExposureTimeModeSubquery
              coadds
            }
          }
          gnirsIfu @include(if: $$includeGnirsIfu) {
            initialGrating
            initialFilter
            initialPrism
            initialCamera
            grating
            filter
            fpu
            initialFpu
            telescopeConfigs $TelescopeConfigSpecSubquery
            prism
            camera
            centralWavelengths {
              centralWavelength $WavelengthSubquery
              exposureTimeMode $ExposureTimeModeSubquery
              coadds
            }
            initialCentralWavelengths {
              centralWavelength $WavelengthSubquery
              exposureTimeMode $ExposureTimeModeSubquery
              coadds
            }
            defaultDecker
            explicitDecker
            explicitReadMode
            defaultWellDepth
            explicitWellDepth
            explicitFocusMotorSteps
            telluricType {
              tag
              starTypes
              count
            }
            acquisition {
              explicitAcquisitionType
              explicitFilter
              skyOffset $OffsetSubquery
              exposureTimeMode $ExposureTimeModeSubquery
              explicitExposureTimeMode $ExposureTimeModeSubquery
              coadds
            }
          }
          ghostIfu @include(if: $$includeGhostIfu) {
            stepCount
            resolutionMode
            red {
              exposureTimeMode $ExposureTimeModeSubquery
              defaultBinning
              explicitBinning
              defaultReadMode
              explicitReadMode
            }
            blue {
              exposureTimeMode $ExposureTimeModeSubquery
              defaultBinning
              explicitBinning
              defaultReadMode
              explicitReadMode
            }
            defaultIfu1Agitator
            explicitIfu1Agitator
            defaultIfu2Agitator
            explicitIfu2Agitator
            skyPosition $CoordinatesSubquery
          }
          scorpioLongSlit @include(if: $$includeScorpioLongSlit) {
            fpu
            g $ExposureTimeModeSubquery
            r $ExposureTimeModeSubquery
            i $ExposureTimeModeSubquery
            z $ExposureTimeModeSubquery
            defaultTelescopeConfigs $SlitTelescopeConfigsSubquery
            explicitTelescopeConfigs $SlitTelescopeConfigsSubquery
            repeats
          }
          scorpioImaging @include(if: $$includeScorpioImaging) {
            channelSelection
          }
          visitor @include(if: $$includeVisitor) {
            mode
            centralWavelength $WavelengthSubquery
            agsDiameter $AngleSubquery
            scienceFovDiameter $AngleSubquery
            name
            totalRequestTime $TimeSpanSubquery
          }
          exchange @include(if: $$includeExchange) {
            keckInstrument
            subaruInstrument
            totalRequestTime $TimeSpanSubquery
          }
          daytimeCalibration @include(if: $$includeDaytimeCalibration) {
            instrument
            calibrationSets {
              kind
              count
              explicitCount
              gcal {
                continuum
                arcs
                filter
                diffuser
                shutter
              }
              gmosNorth $GmosNorthDynamicConfigSubquery
              gmosSouth $GmosSouthDynamicConfigSubquery
              flamingos2 $Flamingos2DynamicConfigSubquery
              igrins2 $Igrins2DynamicConfigSubquery
              gnirs $GnirsDynamicConfigSubquery
              ghost $GhostDynamicConfigSubquery
            }
            ghost {
              resolutionMode
            }
            gnirs {
              wellDepth
            }
          }
        }
      """
