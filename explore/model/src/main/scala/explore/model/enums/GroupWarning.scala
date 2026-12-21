// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.model.enums

import cats.Order
import cats.derived.*

enum GroupWarning(val shortMsg: String, val longMsg: String) derives Order:
  // Declared first so that it heads a group's warnings, the first of which is the one shown for
  // the group. Listed only in the Program Overview: see `ProgramSummaries.overviewGroupWarnings`.
  case Unschedulable
      extends GroupWarning("Can't complete", "This group can't be completed without action.")
  case BandMismatch
      extends GroupWarning("Mismatched Science Bands",
                           "All observations in an AND group must have the same science band."
      )
  case SiteMismatch
      extends GroupWarning("Mismatched Sites",
                           "All observations in an AND group must be at the same site."
      )
  case UndefinedObservations
      extends GroupWarning("Undefined Observations", "Group contains undefined observations.")
  case UnapprovedObservations
      extends GroupWarning("Unapproved Observations", "Group contains unapproved observations.")
