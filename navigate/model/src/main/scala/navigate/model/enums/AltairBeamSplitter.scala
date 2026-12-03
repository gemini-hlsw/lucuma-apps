// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package navigate.model.enums

import lucuma.core.util.Enumerated

/**
 * The Altair beam splitters, named as in TCC. The name is also what the TCS record takes, in upper
 * case.
 */
enum AltairBeamSplitter(val tag: String) derives Enumerated {
  case Bs589     extends AltairBeamSplitter("bs_589")
  case Bs8502500 extends AltairBeamSplitter("bs_850_2500")
  case Bs8505000 extends AltairBeamSplitter("bs_850_5000")
}
