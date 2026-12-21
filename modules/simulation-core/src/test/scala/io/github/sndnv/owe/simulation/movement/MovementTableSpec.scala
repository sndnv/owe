package io.github.sndnv.owe.simulation.movement

import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.api.movement.Goal
import io.github.sndnv.owe.api.movement.MovementStatus
import io.github.sndnv.owe.api.movement.Roaming
import io.github.sndnv.owe.simulation.SimulationState
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.immutable.SortedSet
import scala.collection.mutable

class MovementTableSpec extends AnyFlatSpec with Matchers {
  import MovementTableSpec.emptyTable
  import MovementTableSpec.entry
  import MovementTableSpec.goal
  import MovementTableSpec.moved
  import MovementTableSpec.walker

  "A MovementTable" should "locate walkers as idle entries without goals" in {
    val table = emptyTable()
    table.locate(entity = walker(2), location = 7)

    table.contains(walker(2)) shouldBe true
    table.contains(walker(1)) shouldBe false
    table.entryOf(walker(2)) shouldBe SimulationState.MovementEntry(
      entity = walker(2),
      location = 7,
      status = MovementStatus.Idle,
      goal = None,
      shared = false,
      priority = 0,
      requested = Tick(0L),
      target = EntityId.Empty,
      path = Vector.empty,
      versions = Vector.empty,
      step = 0,
      progress = 0,
      walks = 0,
      roam = None,
      held = false,
      denied = 0
    )
    an[IllegalArgumentException] should be thrownBy table.entryOf(walker(1))
    an[IllegalArgumentException] should be thrownBy table.request(
      entity = walker(1),
      goal = goal(1),
      priority = 0,
      shared = false,
      tick = Tick(0L)
    )
  }

  it should "queue requests by priority, then tick, then walker" in {
    val table = emptyTable()
    (0 until 5).foreach(index => table.locate(entity = walker(index), location = index))
    table.request(entity = walker(3), goal = goal(1), priority = 1, shared = false, tick = Tick(4L))
    table.request(entity = walker(4), goal = goal(2), priority = 0, shared = false, tick = Tick(6L))
    table.request(entity = walker(1), goal = goal(3), priority = 0, shared = true, tick = Tick(6L))
    table.request(entity = walker(2), goal = goal(4), priority = 0, shared = false, tick = Tick(5L))
    table.request(entity = walker(0), goal = goal(5), priority = 2, shared = false, tick = Tick(1L))

    table.queued shouldBe Vector(2, 1, 4, 3, 0).map(walker)
    table.entryOf(walker(1)).status shouldBe MovementStatus.Waiting
    table.entryOf(walker(1)).goal shouldBe Some(goal(3))
    table.entryOf(walker(1)).shared shouldBe true
    table.entryOf(walker(1)).priority shouldBe 0
    table.entryOf(walker(1)).requested shouldBe Tick(6L)
    table.entryOf(walker(2)).shared shouldBe false
  }

  it should "replace a walker's queued request and clear its last result" in {
    val table = emptyTable()
    (0 until 3).foreach(index => table.locate(entity = walker(index), location = index))
    table.request(entity = walker(0), goal = goal(1), priority = 0, shared = true, tick = Tick(1L))
    table.request(entity = walker(1), goal = goal(2), priority = 1, shared = false, tick = Tick(1L))
    table.serve(budget = 1)(entry => (routed(entry), 1)): Unit
    table.advance(entry => moved(entry.copy(location = entry.path(1), step = 1, progress = 5))): Unit
    table.request(entity = walker(1), goal = goal(3), priority = 2, shared = true, tick = Tick(2L))
    table.request(entity = walker(0), goal = goal(4), priority = 3, shared = false, tick = Tick(2L))

    table.queued shouldBe Vector(walker(1), walker(0))
    table.entryOf(walker(0)).goal shouldBe Some(goal(4))
    table.entryOf(walker(0)).shared shouldBe false
    table.entryOf(walker(1)).shared shouldBe true
    table.entryOf(walker(0)).target shouldBe EntityId.Empty
    table.entryOf(walker(0)).location shouldBe 1
    table.entryOf(walker(0)).path shouldBe Vector.empty
    table.entryOf(walker(0)).versions shouldBe Vector.empty
    table.entryOf(walker(0)).step shouldBe 0
    table.entryOf(walker(0)).progress shouldBe 0
    table.entryOf(walker(1)).goal shouldBe Some(goal(3))
  }

  it should "advance only moving walkers, in walker order, and return them with the steps they entered" in {
    val table = emptyTable()
    (0 until 5).foreach(index => table.locate(entity = walker(index), location = index))
    (0 until 4).foreach(index =>
      table.request(entity = walker(index), goal = goal(index), priority = 0, shared = false, tick = Tick(1L))
    )
    table.serve(budget = 3)(entry =>
      (if (entry.entity == walker(1)) entry.copy(status = MovementStatus.Failed) else routed(entry), 1)
    ): Unit
    val advanced = mutable.ArrayBuffer.empty[EntityId]
    val result = table.advance { entry =>
      advanced += entry.entity
      if (entry.entity == walker(2))
        moved(entry = entry.copy(status = MovementStatus.Arrived, path = Vector.empty), entered = Vector(3, 4))
      else moved(entry.copy(progress = entry.progress + 1))
    }

    result.map(found => (found.entry.entity, found.entry.status, found.entered)) shouldBe Vector(
      (walker(0), MovementStatus.Moving, Vector.empty),
      (walker(2), MovementStatus.Arrived, Vector(3, 4))
    )
    advanced.toVector shouldBe Vector(walker(0), walker(2))
    table.state.map(entry => (entry.status, entry.progress)) shouldBe Vector(
      (MovementStatus.Moving, 1),
      (MovementStatus.Failed, 0),
      (MovementStatus.Arrived, 0),
      (MovementStatus.Waiting, 0),
      (MovementStatus.Idle, 0)
    )
    table.advance(entry => moved(entry.copy(status = MovementStatus.Arrived))).map(_.entry.entity) shouldBe Vector(walker(0))
    table.advance(entry => moved(entry)) shouldBe Vector.empty
  }

  it should "advance every walker from the entries at the start of the stage and queue new requests" in {
    val table = emptyTable()
    (0 until 6).foreach(index => table.locate(entity = walker(index), location = index))
    (0 until 6).foreach(index =>
      table.request(entity = walker(index), goal = goal(index), priority = 0, shared = false, tick = Tick(1L))
    )
    table.serve(budget = 6)(entry => (routed(entry), 1)): Unit
    val seen = mutable.ArrayBuffer.empty[Int]
    val outcomes = Vector(MovementStatus.Moving, MovementStatus.Waiting, MovementStatus.GoalLost, MovementStatus.RoadLost)
    val result = table.advance { entry =>
      seen += table.entryOf(walker((entry.entity.index + 1) % 6)).location
      val status = outcomes(entry.entity.index % outcomes.size)
      moved(entry.copy(location = entry.location + 10, status = status, requested = Tick(2L)))
    }

    result.map(_.entry.location) shouldBe (10 until 16).toVector
    seen.toVector shouldBe Vector(1, 2, 3, 4, 5, 0)
    table.state.map(_.status) shouldBe outcomes ++ outcomes.take(2)
    table.queued shouldBe Vector(walker(1), walker(5))
  }

  it should "replace requests with roaming entries and advance roaming walkers" in {
    val table = emptyTable()
    (0 until 4).foreach(index => table.locate(entity = walker(index), location = index))
    (0 until 4).foreach(index =>
      table.request(entity = walker(index), goal = goal(index), priority = 0, shared = false, tick = Tick(1L))
    )
    val roam = SimulationState.Roam(remaining = 3, choice = Roaming.JunctionChoice.Uniform, blocked = 0, extra = 2)
    (1 until 4).foreach { index =>
      val entry = table.entryOf(walker(index))
      table.roam(entry.copy(status = MovementStatus.Roaming, path = Vector(index, index + 1), walks = 1, roam = Some(roam)))
    }

    table.queued shouldBe Vector(walker(0))
    table
      .advance { entry =>
        if (entry.entity == walker(1)) moved(entry.copy(status = MovementStatus.Failed, path = Vector.empty, roam = None))
        else moved(entry.copy(progress = entry.progress + 1))
      }
      .map(_.entry.entity) shouldBe Vector(1, 2, 3).map(walker)
    table.request(entity = walker(2), goal = goal(5), priority = 0, shared = false, tick = Tick(2L))
    table.lose(walker(3))
    table.state.map(entry => (entry.status, entry.walks, entry.roam)) shouldBe Vector(
      (MovementStatus.Waiting, 0, None),
      (MovementStatus.Failed, 1, None),
      (MovementStatus.Waiting, 1, None),
      (MovementStatus.RoadLost, 1, None)
    )
    table.queued shouldBe Vector(walker(0), walker(2))
  }

  it should "find walkers by location and stop walkers that lost their road, dropping their requests and paths" in {
    val table = emptyTable()
    (0 until 4).foreach(index => table.locate(entity = walker(index), location = index % 2))
    table.request(entity = walker(1), goal = goal(1), priority = 0, shared = false, tick = Tick(1L))
    table.request(entity = walker(2), goal = goal(2), priority = 0, shared = false, tick = Tick(1L))
    table.request(entity = walker(3), goal = goal(3), priority = 0, shared = false, tick = Tick(1L))
    table.serve(budget = 1)(entry => (routed(entry), 1)): Unit
    table.advance(entry => moved(entry.copy(step = 1, progress = 7))): Unit

    table.locatedAt(SortedSet(1)) shouldBe Vector(walker(1), walker(3))
    table.locatedAt(SortedSet(0, 1)) shouldBe Vector(0, 1, 2, 3).map(walker)
    Vector(0, 1, 2).map(walker).foreach(table.lose)
    table.state.map(entry => (entry.status, entry.goal, entry.path, entry.step, entry.progress)) shouldBe Vector(
      (MovementStatus.RoadLost, None, Vector.empty, 0, 0),
      (MovementStatus.RoadLost, Some(goal(1)), Vector.empty, 0, 0),
      (MovementStatus.RoadLost, Some(goal(2)), Vector.empty, 0, 0),
      (MovementStatus.Waiting, Some(goal(3)), Vector.empty, 0, 0)
    )
    table.queued shouldBe Vector(walker(3))
  }

  it should "list and find walkers in walker order, whatever their generations" in {
    val table = emptyTable()
    table.locate(entity = EntityId(index = 3, generation = 0), location = 1)
    table.locate(entity = EntityId(index = 1, generation = 7), location = 6)
    table.locate(entity = EntityId(index = 2, generation = 2), location = 2)
    table.remove(EntityId(index = 3, generation = 0))
    table.locate(entity = EntityId(index = 3, generation = 1), location = 11)
    table.locate(entity = EntityId(index = 0, generation = 4), location = 7)
    table.remove(EntityId(index = 1, generation = 6))
    val expected = Vector(
      EntityId(index = 0, generation = 4),
      EntityId(index = 1, generation = 7),
      EntityId(index = 2, generation = 2),
      EntityId(index = 3, generation = 1)
    )

    table.state.map(_.entity) shouldBe expected
    table.locatedAt(SortedSet(1, 2, 6, 7, 11)) shouldBe expected
    table.contains(EntityId(index = 3, generation = 0)) shouldBe false
    table.contains(EntityId(index = 3, generation = 1)) shouldBe true
    table.contains(EntityId(index = 4, generation = 0)) shouldBe false
    table.contains(EntityId.Empty) shouldBe false
    table.entryOf(EntityId(index = 3, generation = 1)).location shouldBe 11
    an[IllegalArgumentException] should be thrownBy table.entryOf(EntityId(index = 3, generation = 0))
    an[IllegalArgumentException] should be thrownBy table.entryOf(EntityId.Empty)
  }

  it should "reject a walker in the slot of another walker" in {
    val table = emptyTable()
    table.locate(entity = EntityId(index = 3, generation = 0), location = 1)

    an[IllegalArgumentException] should be thrownBy table.locate(entity = EntityId(index = 3, generation = 1), location = 2)
    an[IllegalArgumentException] should be thrownBy table.restore(
      Vector(entry(index = 3, location = 4, path = Vector(4, 5)).copy(entity = EntityId(index = 3, generation = 2)))
    )
    table.state.map(entry => (entry.entity, entry.location)) shouldBe Vector((EntityId(index = 3, generation = 0), 1))
  }

  it should "remove walkers together with their queued requests" in {
    val table = emptyTable()
    (0 until 3).foreach(index => table.locate(entity = walker(index), location = index))
    table.request(entity = walker(0), goal = goal(1), priority = 0, shared = false, tick = Tick(1L))
    table.request(entity = walker(1), goal = goal(2), priority = 0, shared = false, tick = Tick(1L))
    table.remove(walker(1))
    table.remove(walker(2))
    table.remove(walker(5))

    table.queued shouldBe Vector(walker(0))
    table.state.map(_.entity) shouldBe Vector(walker(0))
  }

  it should "serve requests in order until the budget is used up, finishing every search it starts" in {
    def served(budget: Int, expansions: Vector[Int]): (Vector[EntityId], Vector[MovementStatus], Vector[EntityId]) = {
      val table = emptyTable()
      val searched = mutable.ArrayBuffer.empty[EntityId]
      expansions.indices.foreach { index =>
        table.locate(entity = walker(index), location = index)
        table.request(entity = walker(index), goal = goal(index), priority = 0, shared = false, tick = Tick(index.toLong))
      }
      val result = table.serve(budget) { entry =>
        searched += entry.entity
        (routed(entry), expansions(entry.entity.index))
      }
      searched.toVector shouldBe result
      (result, table.state.map(_.status), table.queued)
    }
    val waiting = MovementStatus.Waiting
    val moving = MovementStatus.Moving

    served(budget = 0, expansions = Vector(1, 1)) shouldBe (Vector.empty, Vector(waiting, waiting), Vector(0, 1).map(walker))
    served(budget = 1, expansions = Vector(5, 3)) shouldBe (Vector(walker(0)), Vector(moving, waiting), Vector(walker(1)))
    served(budget = 8, expansions = Vector(5, 3, 4)) shouldBe
      (Vector(0, 1).map(walker), Vector(moving, moving, waiting), Vector(walker(2)))
    served(budget = 9, expansions = Vector(5, 3, 4)) shouldBe (Vector(0, 1, 2).map(walker), Vector.fill(3)(moving), Vector.empty)
    served(budget = 1, expansions = Vector(0, 0, 2, 1)) shouldBe
      (Vector(0, 1, 2).map(walker), Vector(moving, moving, moving, waiting), Vector(walker(3)))
    served(budget = Int.MaxValue, expansions = Vector(Int.MaxValue - 1, Int.MaxValue, 1)) shouldBe
      (Vector(0, 1).map(walker), Vector(moving, moving, waiting), Vector(walker(2)))
  }

  it should "list its entries by walker and requeue waiting entries when restored" in {
    val table = emptyTable()
    (0 until 4).foreach(index => table.locate(entity = walker(3 - index), location = index))
    table.request(entity = walker(2), goal = goal(1), priority = 1, shared = false, tick = Tick(1L))
    table.request(entity = walker(3), goal = goal(2), priority = 0, shared = true, tick = Tick(2L))
    table.request(entity = walker(1), goal = goal(3), priority = 0, shared = false, tick = Tick(3L))
    table.serve(budget = 1)(entry => (routed(entry), 1)): Unit
    val restored = emptyTable()
    restored.restore(table.state)

    table.state.map(_.entity) shouldBe Vector(0, 1, 2, 3).map(walker)
    restored.state shouldBe table.state
    restored.queued shouldBe Vector(walker(1), walker(2))
    restored.queued shouldBe table.queued
  }

  it should "grant claims on free tiles in walker order, count denials and block walkers at their limit" in {
    val table = emptyTable()
    val roam = SimulationState.Roam(remaining = 3, choice = Roaming.JunctionChoice.Uniform, blocked = 0, extra = 0)
    table.restore(
      Vector(
        entry(index = 0, location = 0, path = Vector(0, 1, 2)).copy(denied = 2),
        entry(index = 1, location = 2, path = Vector.empty).copy(status = MovementStatus.Idle, goal = None),
        entry(index = 2, location = 4, path = Vector(4, 1)).copy(status = MovementStatus.Roaming, roam = Some(roam)),
        entry(index = 3, location = 6, path = Vector(6, 7)).copy(held = true, progress = 9),
        entry(index = 4, location = 8, path = Vector(8, 7)).copy(status = MovementStatus.Roaming, roam = Some(roam), denied = 1),
        entry(index = 5, location = 1, path = Vector(1, 6)),
        entry(index = 6, location = 12, path = Vector(11, 12, 2)).copy(step = 1, denied = 2),
        entry(index = 7, location = 14, path = Vector.empty).copy(status = MovementStatus.Waiting)
      )
    )
    val limits = Vector(Some(5), Some(5), Some(5), Some(5), Some(3), None, Some(3), Some(1))

    table.claim(walker => limits(walker.index)) shouldBe Vector(walker(6))
    table.state.map(found => (found.status, found.held, found.denied)) shouldBe Vector(
      (MovementStatus.Moving, true, 0),
      (MovementStatus.Idle, false, 0),
      (MovementStatus.Roaming, false, 1),
      (MovementStatus.Moving, true, 0),
      (MovementStatus.Roaming, false, 2),
      (MovementStatus.Moving, false, 0),
      (MovementStatus.Blocked, false, 0),
      (MovementStatus.Waiting, false, 0)
    )
    table.entryOf(walker(6)) shouldBe entry(index = 6, location = 12, path = Vector.empty).copy(status = MovementStatus.Blocked)

    table.claim(walker => limits(walker.index)) shouldBe Vector(walker(4))
    table.state.map(found => (found.status, found.held, found.denied, found.roam)) shouldBe Vector(
      (MovementStatus.Moving, true, 0, None),
      (MovementStatus.Idle, false, 0, None),
      (MovementStatus.Roaming, false, 2, Some(roam)),
      (MovementStatus.Moving, true, 0, None),
      (MovementStatus.Blocked, false, 0, None),
      (MovementStatus.Moving, false, 0, None),
      (MovementStatus.Blocked, false, 0, None),
      (MovementStatus.Waiting, false, 0, None)
    )
    table.entryOf(walker(4)).path shouldBe Vector.empty
    table.entryOf(walker(4)).goal shouldBe Some(goal(4))

    table.lose(walker(0))
    table.request(entity = walker(3), goal = goal(3), priority = 0, shared = false, tick = Tick(2L))
    table.request(entity = walker(2), goal = goal(2), priority = 0, shared = false, tick = Tick(2L))
    table.state.take(4).map(found => (found.status, found.held, found.denied)) shouldBe Vector(
      (MovementStatus.RoadLost, false, 0),
      (MovementStatus.Idle, false, 0),
      (MovementStatus.Waiting, false, 0),
      (MovementStatus.Waiting, false, 0)
    )
    table.claim(walker => limits(walker.index)) shouldBe Vector.empty
  }

  it should "keep tiles for their occupants, even ones about to leave or sharing a tile, and grant each tile once" in {
    val table = emptyTable()
    table.restore(
      Vector(
        entry(index = 0, location = 0, path = Vector(0, 1)),
        entry(index = 1, location = 1, path = Vector(1, 2)),
        entry(index = 2, location = 3, path = Vector(3, 2)),
        entry(index = 3, location = 3, path = Vector(3, 4))
      )
    )

    table.claim(_ => Some(1)) shouldBe Vector(walker(0), walker(2))
    table.state.map(found => (found.status, found.held)) shouldBe Vector(
      (MovementStatus.Blocked, false),
      (MovementStatus.Moving, true),
      (MovementStatus.Blocked, false),
      (MovementStatus.Moving, true)
    )
  }

  it should "index walkers by the chunk of their location while they move, change status, leave and are restored" in {
    val table = emptyTable()
    (0 until 4).foreach(index => table.locate(entity = walker(index), location = index * 5))
    table.locate(entity = walker(4), location = 1)

    table.chunked shouldBe Vector(0 -> walker(0), 0 -> walker(4), 1 -> walker(1), 2 -> walker(2), 3 -> walker(3))

    table.request(entity = walker(0), goal = goal(1), priority = 0, shared = false, tick = Tick(1L))
    table.serve(budget = 1)(entry => (routed(entry), 1)): Unit
    table.advance(entry => moved(entry.copy(location = 6, step = 1))): Unit
    table.locate(entity = walker(4), location = 9)
    table.lose(walker(1))
    table.remove(walker(2))

    table.locatedIn(0) shouldBe Vector.empty
    table.locatedIn(1) shouldBe Vector(walker(0), walker(1), walker(4))
    table.locatedIn(2) shouldBe Vector.empty
    table.chunked shouldBe Vector(1 -> walker(0), 1 -> walker(1), 1 -> walker(4), 3 -> walker(3))

    val restored = emptyTable()
    restored.restore(table.state)
    restored.chunked shouldBe table.chunked
  }

  it should "count the flow-field keys of waiting and moving walkers, deriving a key only when a walker's goal, sharing or following changes" in {
    val derived = mutable.ArrayBuffer.empty[Int]
    val table = MovementTable(
      chunks = 4,
      chunkOf = location => location / 5,
      fieldKeyOf = found => {
        derived += found.entity.index
        found.goal.collect { case Goal.ToTile(_, tile) if found.shared => FlowFields.Key(layer = 0, profile = 0, goal = tile) }
      }
    )
    def key(x: Int): FlowFields.Key = FlowFields.Key(layer = 0, profile = 0, goal = TileCoordinate(x = x, y = 0))
    def request(index: Int, x: Int, shared: Boolean): Unit =
      table.request(entity = walker(index), goal = goal(x), priority = 0, shared = shared, tick = Tick(1L))
    (0 until 4).foreach(index => table.locate(entity = walker(index), location = index))

    request(index = 0, x = 7, shared = true)
    request(index = 1, x = 7, shared = true)
    request(index = 2, x = 8, shared = true)
    request(index = 3, x = 9, shared = false)
    table.fieldKeys shouldBe Vector(key(7), key(8))

    table.serve(budget = 4) { found =>
      (if (found.entity == walker(1)) found.copy(status = MovementStatus.Arrived) else routed(found), 1)
    } shouldBe (0 until 4).map(walker)
    table.fieldKeys shouldBe Vector(key(7), key(8))
    val after = Vector(MovementStatus.Waiting, MovementStatus.Arrived, MovementStatus.Arrived, MovementStatus.Moving)
    table.advance(found => moved(found.copy(status = after(found.entity.index)))).size shouldBe 3
    table.fieldKeys shouldBe Vector(key(7))
    derived.toVector shouldBe Vector(0, 1, 2, 3)

    request(index = 0, x = 9, shared = true)
    table.fieldKeys shouldBe Vector(key(9))
    val stored = table.entryOf(walker(0))
    table.remove(walker(0))
    table.fieldKeys shouldBe Vector.empty
    table.restore(Vector(stored))
    table.fieldKeys shouldBe Vector(key(9))
    table.restore(Vector(stored.copy(shared = false)))
    table.fieldKeys shouldBe Vector.empty
    derived.toVector shouldBe Vector(0, 1, 2, 3, 0, 0, 0)
  }

  private def routed(entry: SimulationState.MovementEntry): SimulationState.MovementEntry =
    entry.copy(status = MovementStatus.Moving, path = Vector(entry.location, entry.location + 1, entry.location + 2))
}

object MovementTableSpec {
  def emptyTable(): MovementTable = MovementTable(chunks = 4, chunkOf = location => location / 5, fieldKeyOf = _ => None)

  def walker(index: Int): EntityId = EntityId(index = index, generation = 0)

  def goal(x: Int): Goal = Goal.ToTile(layer = "test.land", tile = TileCoordinate(x = x, y = 0))

  def moved(entry: SimulationState.MovementEntry, entered: Vector[Int] = Vector.empty): Motion.Advanced =
    Motion.Advanced(entry = entry, entered = entered)

  def entry(index: Int, location: Int, path: Vector[Int]): SimulationState.MovementEntry =
    SimulationState.MovementEntry(
      entity = walker(index),
      location = location,
      status = MovementStatus.Moving,
      goal = Some(goal(index)),
      shared = false,
      priority = 0,
      requested = Tick(0L),
      target = EntityId.Empty,
      path = path,
      versions = Vector.empty,
      step = 0,
      progress = 0,
      walks = 0,
      roam = None,
      held = false,
      denied = 0
    )
}
