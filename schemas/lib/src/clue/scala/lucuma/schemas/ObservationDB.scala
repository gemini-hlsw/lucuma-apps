// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.schemas

import clue.annotation.GraphQLSchema
import lucuma.core.enums
import lucuma.core.math.BrightnessUnits.*
import lucuma.core.math.dimensional.*
import lucuma.core.model.*
import lucuma.core.model.group.GroupConstraintWaiver
import lucuma.core.model.sequence.*
import lucuma.core.util
import lucuma.core.util.Of

// gql: import io.circe.refined.*
// gql: import lucuma.schemas.decoders.given
// gql: import lucuma.odb.json.sequence.given

@GraphQLSchema
trait ObservationDB {

  object Scalars {
    // Ids
    type AtomId                    = Atom.Id
    type AttachmentId              = Attachment.Id
    type CallForProposalsId        = CallForProposals.Id
    type ChronicleId               = scala.Long
    type ClientId                  = Client.Id        // TODO Remove when it's removed from the schema
    type ConfigurationRequestId    = ConfigurationRequest.Id
    type DatasetId                 = Dataset.Id
    type ExecutionEventId          = ExecutionEvent.Id
    type GroupConstraintWaiverId   = GroupConstraintWaiver.Id
    type GroupId                   = Group.Id
    type IdempotencyKey            = util.IdempotencyKey
    type ObservationId             = Observation.Id
    type ProgramId                 = Program.Id
    type ProgramNoteId             = ProgramNote.Id
    type ProgramUserId             = ProgramUser.Id
    type StepId                    = Step.Id
    type TargetId                  = Target.Id
    // The ODB defines TooTrigger in its own project rather than lucuma-core while
    // the design settles, so there is no Gid to map onto here yet.  Explore does
    // not query ToO triggers; tighten this when TooTrigger moves to core.
    type TooTriggerId              = String
    type UserId                    = User.Id
    type VisitId                   = Visit.Id
    // Basic types
    type BigDecimal                = scala.BigDecimal
    type Long                      = scala.Long
    // Formatted strings
    type DmsString                 = String
    type EpochString               = String
    type HmsString                 = String
    type UserInvitationId          = String
    type UserInvitationKey         = String
    // Refined
    type Extinction                = NonNegBigDecimal // """Non-negative floating-point value."""
    type NonEmptyString            = eu.timepit.refined.types.string.NonEmptyString
    type NonNegBigDecimal          = eu.timepit.refined.types.numeric.NonNegBigDecimal
    type NonNegInt                 = eu.timepit.refined.types.numeric.NonNegInt
    type NonNegLong                = eu.timepit.refined.types.numeric.NonNegLong
    type NonNegShort               = eu.timepit.refined.types.numeric.NonNegShort
    type PosBigDecimal             = eu.timepit.refined.types.numeric.PosBigDecimal
    type PosInt                    = eu.timepit.refined.types.numeric.PosInt
    type PosLong                   = eu.timepit.refined.types.numeric.PosLong
    type PosShort                  = eu.timepit.refined.types.numeric.PosShort
    // Core Types
    type DatasetFilename           = lucuma.core.model.sequence.Dataset.Filename
    type EmailAddress              = lucuma.core.data.EmailAddress
    type ProposalReferenceLabel    = lucuma.core.model.ProposalReference
    type ProgramReferenceLabel     = lucuma.core.model.ProgramReference
    type ObservationReferenceLabel = lucuma.core.model.ObservationReference
    type DatasetReferenceLabel     = lucuma.core.model.sequence.DatasetReference
    type Semester                  = lucuma.core.model.Semester
    type SignalToNoise             = lucuma.core.math.SignalToNoise
    type Timestamp                 = lucuma.core.util.Timestamp
    type Date                      = java.time.LocalDate
  }

  object Enums {
    type AltairMode                          = enums.AltairMode
    type AltairNdFilter                      = enums.AltairNdFilter
    type ArchiveDuplicationState             = lucuma.schemas.model.enums.ArchiveDuplicationState
    type ArcType                             = enums.ArcType
    type AtomExecutionState                  = lucuma.schemas.model.enums.AtomExecutionState
    type AtomStage                           = enums.AtomStage
    type AttachmentType                      = enums.AttachmentType
    type Band                                = enums.Band
    type BlindOffsetType                     = lucuma.schemas.model.enums.BlindOffsetType
    type Breakpoint                          = enums.Breakpoint
    type BrightnessIntegratedUnits           = Units Of Brightness[Integrated]
    type BrightnessSurfaceUnits              = Units Of Brightness[Surface]
    type CalculationState                    = lucuma.core.util.CalculationState
    type CalibrationRole                     = enums.CalibrationRole
    type CalibrationSetType                  = enums.CalibrationSetType
    type ConditionsExpectationType           = enums.ConditionsExpectationType
    type ConditionsMeasurementSource         = enums.ConditionsMeasurementSource
    type GeminiCallForProposalsType          = enums.GeminiCallForProposalsType
    type SubaruCallForProposalsType          = enums.SubaruCallForProposalsType
    type Observatory                         = enums.Observatory
    type ExchangePartner                     = enums.ExchangePartner
    type KeckInstrument                      = enums.KeckInstrument
    type SubaruInstrument                    = enums.SubaruInstrument
    type CassRotator                         = enums.CassRotator
    type CatalogName                         = enums.CatalogName
    type ChargeClass                         = enums.ChargeClass
    type CloneSequenceMode                   = enums.CloneSequenceMode
    type CloudExtinctionPreset               = CloudExtinction.Preset
    type ConfigurationRequestStatus          = enums.ConfigurationRequestStatus
    type ConsiderForBand3                    = enums.ConsiderForBand3
    type CoolStarTemperature                 = enums.CoolStarTemperature
    type DatasetQaState                      = enums.DatasetQaState
    type DatasetStage                        = enums.DatasetStage
    type EducationalStatus                   = enums.EducationalStatus
    type EmailStatus                         = enums.EmailStatus
    type EphemerisKeyType                    = enums.EphemerisKeyType
    type FieldLens                           = enums.FieldLens
    type FilterType                          = enums.FilterType
    type FixedGridOrder                      = enums.FixedGridOrder
    type Flamingos2AcquisitionType           = enums.Flamingos2AcquisitionType
    type Flamingos2CustomSlitWidth           = enums.Flamingos2CustomSlitWidth
    type Flamingos2Decker                    = enums.Flamingos2Decker
    type Flamingos2Disperser                 = enums.Flamingos2Disperser
    type Flamingos2Filter                    = enums.Flamingos2Filter
    type Flamingos2Fpu                       = enums.Flamingos2Fpu
    type Flamingos2LyotWheel                 = enums.Flamingos2LyotWheel
    type Flamingos2ReadMode                  = enums.Flamingos2ReadMode
    type Flamingos2ReadoutMode               = enums.Flamingos2ReadoutMode
    type Flamingos2Reads                     = enums.Flamingos2Reads
    type Flamingos2WindowCover               = enums.Flamingos2WindowCover
    type FluxDensityContinuumIntegratedUnits = Units Of FluxDensityContinuum[Integrated]
    type FluxDensityContinuumSurfaceUnits    = Units Of FluxDensityContinuum[Surface]
    type FocalPlane                          = enums.FocalPlane
    type GalaxySpectrum                      = enums.GalaxySpectrum
    type GcalArc                             = enums.GcalArc
    type GcalContinuum                       = enums.GcalContinuum
    type GcalDiffuser                        = enums.GcalDiffuser
    type GcalFilter                          = enums.GcalFilter
    type GcalShutter                         = enums.GcalShutter
    type Gender                              = enums.Gender
    type GhostIfu1FiberAgitator              = enums.GhostIfu1FiberAgitator
    type GhostIfu2FiberAgitator              = enums.GhostIfu2FiberAgitator
    type GhostReadMode                       = enums.GhostReadMode
    type GhostResolutionMode                 = enums.GhostResolutionMode
    type GhostBinning                        = enums.GhostBinning
    type GmosAmpCount                        = enums.GmosAmpCount
    type GmosAmpGain                         = enums.GmosAmpGain
    type GmosAmpReadMode                     = enums.GmosAmpReadMode
    type GmosCustomSlitWidth                 = enums.GmosCustomSlitWidth
    type GmosMosAcquisitionType              = enums.GmosMosAcquisitionType
    type GmosGratingOrder                    = enums.GmosGratingOrder
    type GmosDtax                            = enums.GmosDtax
    type ImagingVariantType                  = enums.ImagingVariantType
    type GmosNorthBuiltinFpu                 = enums.GmosNorthFpu
    type GmosNorthDetector                   = enums.GmosNorthDetector
    type GmosNorthGrating                    = enums.GmosNorthGrating
    type GmosNorthFilter                     = enums.GmosNorthFilter
    type GmosNorthStageMode                  = enums.GmosNorthStageMode
    type GmosRoi                             = enums.GmosRoi
    type GmosSouthBuiltinFpu                 = enums.GmosSouthFpu
    type GmosSouthDetector                   = enums.GmosSouthDetector
    type GmosSouthGrating                    = enums.GmosSouthGrating
    type GmosSouthFilter                     = enums.GmosSouthFilter
    type GmosSouthStageMode                  = enums.GmosSouthStageMode
    type GmosBinning                         = enums.GmosBinning
    type GmosIfuAcquisitionRoi               = enums.GmosIfuAcquisitionRoi
    type GmosLongSlitAcquisitionRoi          = enums.GmosLongSlitAcquisitionRoi
    type GmosNorthIfuFpu                     = enums.GmosNorthIfuFpu
    type GmosSouthIfuFpu                     = enums.GmosSouthIfuFpu
    type GnirsAcquisitionMirror              = enums.GnirsAcquisitionMirror
    type GnirsAcquisitionType                = enums.GnirsAcquisitionType
    type GnirsCamera                         = enums.GnirsCamera
    type GnirsDecker                         = enums.GnirsDecker
    type GnirsFilter                         = enums.GnirsFilter
    type GnirsGrating                        = enums.GnirsGrating
    type GnirsFpuIfu                         = enums.GnirsFpuIfu
    type GnirsFpuOther                       = enums.GnirsFpuOther
    type GnirsFpuSlit                        = enums.GnirsFpuSlit
    type GnirsPrism                          = enums.GnirsPrism
    type GnirsReadMode                       = enums.GnirsReadMode
    type GnirsWellDepth                      = enums.GnirsWellDepth
    type GuideProbe                          = enums.GuideProbe
    type GuideState                          = enums.StepGuideState
    type HiiRegionSpectrum                   = enums.HIIRegionSpectrum
    type ImageQualityPreset                  = ImageQuality.Preset
    type ImagingCapability                   = enums.ImagingCapability
    type Instrument                          = enums.Instrument
    type LineFluxIntegratedUnits             = Units Of LineFlux[Integrated]
    type LineFluxSurfaceUnits                = Units Of LineFlux[Surface]
    type MosPreImaging                       = enums.MosPreImaging
    type MultipleFiltersMode                 = enums.MultipleFiltersMode
    type ObsActiveStatus                     = enums.ObsActiveStatus
    type ObservationWorkflowState            = enums.ObservationWorkflowState
    type ObservationPriority                 = enums.ObservationPriority
    type ObservationQaState                  = enums.ObservationQaState
    type ObsStatus                           = enums.ObsStatus
    type ObserveClass                        = enums.ObserveClass
    type ObservationValidationCode           = enums.ObservationValidationCode
    type ObservingModeType                   = enums.ObservingModeType
    type OffsetPurpose                       = enums.OffsetPurpose
    type Partner                             = enums.Partner
    type PlanetSpectrum                      = enums.PlanetSpectrum
    type PlanetaryNebulaSpectrum             = enums.PlanetaryNebulaSpectrum
    type ProgramStatus                       = enums.ProgramStatus
    type ProgramType                         = enums.ProgramType
    type ProgramUserRole                     = enums.ProgramUserRole
    type ProposalStatus                      = enums.ProposalStatus
    type ProposalSummaryGenerationState      = enums.ProposalSummaryGenerationState
    type QuasarSpectrum                      = enums.QuasarSpectrum
    type RandomOffsetShape                   = enums.RandomOffsetShape
    type SchedulingMode                      = enums.SchedulingMode
    type ScienceBand                         = enums.ScienceBand
    type ScienceMode                         = enums.ScienceMode
    type ScorpioFpu                          = enums.ScorpioFpu
    type SequenceCommand                     = enums.SequenceCommand
    type SeeingTrend                         = enums.SeeingTrend
    type SequenceType                        = enums.SequenceType
    type Site                                = enums.Site
    type SkyBackground                       = enums.SkyBackground
    type SlewStage                           = enums.SlewStage
    type SpectroscopyCapability              = enums.SpectroscopyCapability
    type SmartGcalType                       = enums.SmartGcalType
    type StellarLibrarySpectrum              = enums.StellarLibrarySpectrum
    type StepExecutionState                  = lucuma.schemas.model.enums.StepExecutionState
    type StepQaState                         = enums.StepQaState
    type StepStage                           = enums.StepStage
    type StepType                            = enums.StepType
    type TacCategory                         = enums.TacCategory
    type TacPartnerDecision                  = enums.TacPartnerDecision
    type TimeAccountingCategory              = enums.TimeAccountingCategory
    type TimeChargeCorrectionOp              = TimeChargeCorrection.Op
    type TimingWindowInclusion               = enums.TimingWindowInclusion
    type TooActivation                       = enums.TooActivation
    type WaterVapor                          = enums.WaterVapor
    type SlitOffsetMode                      = enums.SlitOffsetMode
    type WavelengthOrder                     = enums.WavelengthOrder
    type VisitorObservingModeType            = enums.VisitorObservingModeType
  }
}
