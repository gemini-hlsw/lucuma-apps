// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package lucuma.ui.primereact

import cats.syntax.all.*
import lucuma.core.util.Enumerated

/** The members to offer in a picker: the selectable ones, plus any obsolete one already in use. */
private[primereact] def enumOptions[A](inUse: IterableOnce[A])(using
  enumerated: Enumerated[A]
): List[A] =
  val used: List[A] = inUse.iterator.toList
  enumerated.all.filter(a => !enumerated.isObsolete(a) || used.contains_(a))
