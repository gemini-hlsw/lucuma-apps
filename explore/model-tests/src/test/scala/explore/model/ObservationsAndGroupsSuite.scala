// Copyright (c) 2016-2026 Association of Universities for Research in Astronomy, Inc. (AURA)
// For license information see LICENSE or https://opensource.org/licenses/BSD-3-Clause

package explore.model

import cats.Order.given
import cats.syntax.all.*
import eu.timepit.refined.types.numeric.NonNegShort
import explore.model.arb.ArbObservation
import lucuma.core.enums.CloneSequenceMode
import munit.ScalaCheckSuite
import org.scalacheck.Gen
import org.scalacheck.Prop.*

import scala.collection.immutable.SortedMap

class ObservationsAndGroupsSuite extends ScalaCheckSuite:
  import ArbObservation.given

  private val Zero: NonNegShort = NonNegShort.unsafeFrom(0)

  private def groupId(n: Long): Group.Id = Group.Id.fromLong(n).get

  private def index(n: Int): NonNegShort = NonNegShort.unsafeFrom(n.toShort)

  private def group(n: Long, parent: Option[Long], at: NonNegShort = Zero): Group =
    Group(
      groupId(n),
      none,
      none,
      none,
      none,
      false,
      false,
      false,
      none,
      none,
      false,
      Nil,
      parent.map(groupId),
      at,
      none,
      none,
      none
    )

  private val obsGen: Gen[Observation] =
    org.scalacheck.Arbitrary.arbitrary[Observation]

  private def obsIn(obs: Observation, parent: Option[Long]): Observation =
    Observation.groupId.replace(parent.map(groupId))(obs)

  // The observations with ids 1, 2, 3... so that they never collide.
  private def numbered(obss: List[Observation]): List[Observation] =
    obss.zipWithIndex.map: (obs, i) =>
      Observation.id.replace(Observation.Id.fromLong(i + 1L).get)(obs)

  // Group 1 holds group 2, which holds group 3. Group 4 is a sibling of 1.
  private val groupList: GroupList =
    SortedMap.from(
      List(group(1, none), group(2, 1L.some), group(3, 2L.some), group(4, none)).map(g => g.id -> g)
    )

  private def state(obss: List[Observation]): ObservationsAndGroups =
    ObservationsAndGroups(SortedMap.from(obss.map(o => o.id -> o)), groupList)

  property("observations under a nested group are found at any depth, not the siblings'"):
    forAll(Gen.listOfN(5, obsGen)): obss =>
      val List(a, b, c, d, e)        = numbered(obss): @unchecked
      val oag: ObservationsAndGroups = state(
        List(obsIn(a, 1L.some),
             obsIn(b, 2L.some),
             obsIn(c, 3L.some),
             obsIn(d, 4L.some),
             obsIn(e, none)
        )
      )
      assertEquals(oag.observationsUnder(groupId(1)).map(_.id).toSet, Set(a.id, b.id, c.id))
      assertEquals(oag.observationsUnder(groupId(2)).map(_.id).toSet, Set(b.id, c.id))
      assertEquals(oag.observationsUnder(groupId(4)).map(_.id), List(d.id))

  test("a group with no observations has none under it"):
    assertEquals(state(Nil).observationsUnder(groupId(1)), Nil)
    assertEquals(state(Nil).descendantGroupIds(groupId(1)), Set(groupId(2), groupId(3)))

  // A clone whose root sits at a free position, so no sibling has to move.
  private def cloneOf(obss: List[Observation]): GroupClone =
    GroupClone(group(10, none, index(5)), List(group(11, 10L.some)), obss.map(obsIn(_, 11L.some)))

  property("adding then removing a clone returns the original state"):
    forAll(Gen.listOfN(3, obsGen)): obss =>
      val List(a, b, c)                   = numbered(obss): @unchecked
      val original: ObservationsAndGroups = state(List(obsIn(a, 1L.some)))
      val clone: GroupClone               = cloneOf(List(b, c))
      assertEquals(original.addClone(clone).removeClone(clone.ids), original)

  property("a clone is read back by its ids"):
    forAll(Gen.listOfN(2, obsGen)): obss =>
      val clone: GroupClone          = cloneOf(numbered(obss))
      val oag: ObservationsAndGroups = state(Nil).addClone(clone)
      assertEquals(oag.cloneWithIds(clone.ids), clone.some)
      assertEquals(oag.removeClone(clone.ids).cloneWithIds(clone.ids), none)

  test("adding a clone moves the siblings at its position down, once"):
    val clone: GroupClone                               = GroupClone(group(10, none), Nil, Nil)
    val oag: ObservationsAndGroups                      = state(Nil).addClone(clone)
    def indexOf(o: ObservationsAndGroups, n: Long): Int =
      o.groups(groupId(n)).parentIndex.value.toInt
    assertEquals(List(10L, 1L, 4L).map(indexOf(oag, _)), List(0, 1, 1))
    // Nested groups are not siblings of the clone.
    assertEquals(indexOf(oag, 2), 0)
    // The siblings are already out of the way, as after the ODB's own update.
    assertEquals(oag.addClone(clone), oag)

  property("removing a clone also removes what was added under it later"):
    forAll(Gen.listOfN(2, obsGen)): obss =>
      val List(a, b)                   = numbered(obss): @unchecked
      val clone: GroupClone            = cloneOf(List(a))
      val added: ObservationsAndGroups = state(Nil).addClone(clone)
      // A calibration group with a calibration, as the Calibrations service adds them.
      val later: ObservationsAndGroups =
        added.copy(
          observations = added.observations + (b.id -> obsIn(b, 12L.some)),
          groups = added.groups + (groupId(12)      -> group(12, 10L.some))
        )
      assertEquals(later.removeClone(clone.ids), state(Nil))

  test("sequence choices are the distinct union ordered None, PendingSteps, AllSteps"):
    import CloneSequenceMode.*
    assertEquals(
      ObservationsAndGroups.mergeSequenceCopyChoices(
        List(List(AllSteps, None), List(PendingSteps, AllSteps), List(None))
      ),
      List(None, PendingSteps, AllSteps)
    )
    assertEquals(
      ObservationsAndGroups.mergeSequenceCopyChoices(List(List(None, AllSteps), List(AllSteps))),
      List(None, AllSteps)
    )

  test("sequence choices are empty when no observation has any"):
    assertEquals(ObservationsAndGroups.mergeSequenceCopyChoices(Nil), Nil)
    assertEquals(ObservationsAndGroups.mergeSequenceCopyChoices(List(Nil, Nil)), Nil)
    assertEquals(state(Nil).sequenceCopyChoices(groupId(1)), Nil)
