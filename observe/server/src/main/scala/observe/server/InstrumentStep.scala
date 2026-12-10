// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package observe.server

import cats.syntax.all.*
import lucuma.core.enums.Instrument
import lucuma.core.enums.LightSinkName
import lucuma.core.math.Wavelength
import lucuma.core.util.TimeSpan
import observe.model.SubsystemOverrides
import observe.server.keywords.Header
import observe.server.keywords.KeywordsClient

import java.time.temporal.ChronoUnit

trait InstrumentStep[F[_]] {
  def instrument: Instrument

  def stepType: StepKind

  // The name used for this instrument in the science fold configuration
  def sfName: LightSinkName

  def defocusB: Option[Length] = Length.Zero.some

  def centralWavelength: Option[Wavelength] // = None

  def observeTimeout: TimeSpan = TimeSpan.unsafeFromDuration(1, ChronoUnit.MINUTES)

  def instrumentHandler(subsystemOverrides: SubsystemOverrides): InstrumentHandler[F]

  def instrumentHeader(client: KeywordsClient[F]): Header[F]

  /** What the view of the step shows beyond the common, as its nod and shuffle setup. */
  def statusGen: StepStatusGen = StepStatusGen.Null

}
