// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package observe.server

trait StepStatusGen:
  // Only such a step can wait for the end of a cycle to stop.
  def isNodAndShuffle: Boolean = false

object StepStatusGen:
  object Null extends StepStatusGen
