package io.github.sndnv.owe.simulation

import io.github.sndnv.owe.api.core.Fixed
import io.github.sndnv.owe.api.core.SpaceId
import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.entity.EntityContext
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.entity.EntityType
import io.github.sndnv.owe.api.entity.Message
import io.github.sndnv.owe.api.entity.Phase
import io.github.sndnv.owe.api.entity.WakeRequest
import io.github.sndnv.owe.api.entity.column.Column
import io.github.sndnv.owe.api.entity.column.ColumnWriter
import io.github.sndnv.owe.api.event.EventHandler
import io.github.sndnv.owe.api.input.ActionHandler
import io.github.sndnv.owe.api.module.EngineApi
import io.github.sndnv.owe.api.module.GameModule
import io.github.sndnv.owe.api.module.ModuleId
import io.github.sndnv.owe.api.module.migration.ColumnState
import io.github.sndnv.owe.api.module.migration.EntityTypeState
import io.github.sndnv.owe.api.module.migration.ModuleMigration
import io.github.sndnv.owe.api.random.RandomPurpose
import io.github.sndnv.owe.api.system.SimulationSystem
import io.github.sndnv.owe.api.system.SystemStage
import io.github.sndnv.owe.api.system.SystemView
import org.scalactic.source.Position
import org.scalatest.Assertion
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class SimulationStateSpec extends AnyFlatSpec with Matchers {
  import SimulationStateSpec.Colony

  "A Simulation" should "capture its allocator, spaces, wake-ups, notifications and columns" in {
    val nests = Vector(EntityId(index = 0, generation = 0), EntityId(index = 2, generation = 0))

    valid shouldBe SimulationState(
      tick = Tick(2L),
      seed = 1L,
      allocator = SimulationState.Allocator(generations = Vector(0, 1, 0, 1), free = Vector(1, 3)),
      spaces = Vector(
        SimulationState.Space(SpaceId(0), Vector(nests(0)), Vector(nests(0) -> Tick(2L)), Vector(nests(0))),
        SimulationState.Space(SpaceId(1), Vector(nests(1)), Vector(nests(1) -> Tick(2L)), Vector(nests(1)))
      ),
      entityTypes = Vector(
        EntityTypeState(
          "colony.nest",
          nests,
          Vector(
            ColumnState.IntValues("count", Vector(0, 0)),
            ColumnState.FixedValues("rate", Vector(Fixed.ratio(3, 4), Fixed.ratio(3, 4))),
            ColumnState.LongValues("total", Vector(1L, 3L)),
            ColumnState.TickValues("since", Vector(Tick(0L), Tick(0L))),
            ColumnState
              .EntityIdValues("latest", Vector(EntityId(index = 1, generation = 0), EntityId(index = 3, generation = 0))),
            ColumnState.BooleanValues("open", Vector(true, true)),
            ColumnState.IntValues("score", Vector(10, 30))
          )
        ),
        EntityTypeState(
          "colony.ant",
          Vector.empty,
          Vector(ColumnState.EntityIdValues("home", Vector.empty), ColumnState.IntValues("left", Vector.empty))
        )
      )
    )
  }

  it should "restore a state that continues exactly like the original" in {
    val original = create(partitions = 2)
    (0 until 41).foreach(_ => original.step())
    val saved = original.snapshot()

    val restored = Simulation.restore(colony, saved, SimulationSettings(partitions = 3, wheelSize = 2, initialCapacity = 1))

    restored.tick shouldBe Tick(41L)
    restored.snapshot() shouldBe saved
    saved.allocator.free should not be sorted
    saved.entityTypes(1).entities should not be empty

    (0 until 40).foreach { _ =>
      original.step()
      restored.step()
    }

    restored.snapshot() shouldBe original.snapshot()
  }

  it should "restore states without sections for types that have no entities" in {
    val restored = Simulation.restore(colony, valid.copy(entityTypes = valid.entityTypes.take(1)), settings)

    restored.snapshot() shouldBe valid
  }

  it should "keep retired entity indices out of use" in {
    val allocator = SimulationState.Allocator(generations = Vector(0, Int.MaxValue, 0, 1), free = Vector(3))

    val restored = Simulation.restore(colony, valid.copy(allocator = allocator), settings)

    restored.snapshot().allocator shouldBe allocator
  }

  it should "reject snapshots between submitting inputs and stepping" in {
    val simulation = create()
    simulation.submit(Seq.empty) shouldBe empty

    an[IllegalArgumentException] should be thrownBy simulation.snapshot()

    simulation.step()

    simulation.snapshot().tick shouldBe Tick(1L)
  }

  it should "reject states that don't match the module's entity types" in {
    val nest = valid.entityTypes(0)
    val ant = valid.entityTypes(1)

    rejects(valid.copy(entityTypes = valid.entityTypes :+ EntityTypeState("colony.unknown", Vector.empty, Vector.empty)))
    rejects(valid.copy(entityTypes = valid.entityTypes :+ ant))
    rejects(valid.copy(entityTypes = Vector(nest, ant.copy(entities = nest.entities.take(1)))))
    rejects(withNestColumns(_.dropRight(1)))
    rejects(withNestColumns(_ :+ ColumnState.IntValues("extra", Vector(0, 0))))
    rejects(withNestColumns(_.updated(0, ColumnState.LongValues("count", Vector(0L, 0L)))))
    rejects(withNestColumns(_.updated(0, ColumnState.IntValues("count", Vector(0)))))
  }

  it should "reject states with inconsistent entities" in {
    val spaces = valid.spaces

    rejects(
      valid.copy(spaces =
        spaces.updated(0, spaces(0).copy(entities = Vector.empty, wakes = Vector.empty, notified = Vector.empty))
      )
    )
    rejects(valid.copy(spaces = spaces.updated(1, spaces(1).copy(entities = spaces(0).entities ++ spaces(1).entities))))
    rejects(valid.copy(spaces = spaces :+ SimulationState.Space(SpaceId(0), Vector.empty, Vector.empty, Vector.empty)))
    rejects(valid.copy(spaces = spaces.reverse))
    rejects(valid.copy(allocator = valid.allocator.copy(generations = Vector(0, -1, 0, 1))))
    rejects(valid.copy(allocator = valid.allocator.copy(generations = Vector(1, 1, 0, 1), free = Vector(1, 3))))
    rejects(valid.copy(allocator = valid.allocator.copy(generations = Vector(0, 1))))
    rejects(valid.copy(allocator = valid.allocator.copy(free = Vector(1))))
    rejects(valid.copy(allocator = valid.allocator.copy(free = Vector(1, 3, 3))))
    rejects(valid.copy(allocator = valid.allocator.copy(free = Vector(0, 1, 3))))
    rejects(withMergedSpace(space => space.copy(entities = space.entities.reverse)))
    rejects(
      valid.copy(entityTypes =
        valid.entityTypes.updated(0, valid.entityTypes(0).copy(entities = valid.entityTypes(0).entities.reverse))
      )
    )
  }

  it should "reject states with invalid wake-ups or notifications" in {
    val spaces = valid.spaces
    val nests = valid.entityTypes(0).entities

    rejects(valid.copy(spaces = spaces.updated(0, spaces(0).copy(wakes = Vector(nests(1) -> Tick(2L))))))
    rejects(valid.copy(spaces = spaces.updated(0, spaces(0).copy(wakes = Vector(nests(0) -> Tick(1L))))))
    rejects(valid.copy(spaces = spaces.updated(0, spaces(0).copy(notified = Vector(nests(1))))))

    val members = merged.spaces(0).entities

    rejects(withMergedSpace(_.copy(wakes = Vector(members(0) -> Tick(5L), members(0) -> Tick(6L)))))
    rejects(withMergedSpace(_.copy(wakes = Vector(members(1) -> Tick(5L), members(0) -> Tick(5L)))))
    rejects(withMergedSpace(_.copy(notified = Vector(members(0), members(0)))))
    rejects(withMergedSpace(_.copy(notified = Vector(members(1), members(0)))))
  }

  it should "restore all entities into one space" in {
    noException should be thrownBy Simulation.restore(colony, merged, settings)
    merged.spaces(0).entities.size should be > 1
  }

  it should "reject invalid settings when restoring" in {
    an[IllegalArgumentException] should be thrownBy Simulation.restore(colony, valid, settings.copy(initialCapacity = 0))
  }

  private val colony = Colony()
  private val settings = SimulationSettings(partitions = 1, wheelSize = 8, initialCapacity = 4)

  private def create(partitions: Int = 1): Simulation =
    Simulation.create(colony, seed = 1L, Seq(SpaceId(0), SpaceId(1)), settings.copy(partitions = partitions))

  private lazy val valid: SimulationState = {
    val simulation = create()
    simulation.step()
    simulation.step()
    simulation.snapshot()
  }

  private lazy val merged: SimulationState =
    valid.copy(spaces =
      Vector(
        SimulationState.Space(
          SpaceId(0),
          valid.spaces.flatMap(_.entities).sorted,
          valid.spaces.flatMap(_.wakes).sortBy(_._1),
          valid.spaces.flatMap(_.notified).sorted
        )
      )
    )

  private def withMergedSpace(edit: SimulationState.Space => SimulationState.Space): SimulationState =
    merged.copy(spaces = merged.spaces.map(edit))

  private def withNestColumns(edit: Vector[ColumnState] => Vector[ColumnState]): SimulationState =
    valid.copy(entityTypes =
      valid.entityTypes.updated(0, valid.entityTypes(0).copy(columns = edit(valid.entityTypes(0).columns)))
    )

  private def rejects(state: SimulationState)(using Position): Assertion =
    an[IllegalArgumentException] should be thrownBy Simulation.restore(colony, state, settings)
}

object SimulationStateSpec {
  final case class Return(amount: Int) extends Message

  final class Colony extends GameModule {
    private val Lifespan: RandomPurpose = RandomPurpose("colony.lifespan")

    object Nest extends EntityType(name = "colony.nest", phase = Phase.Buildings) {
      val count: Column.OfInt = intColumn("count")
      val rate: Column.OfFixed = fixedColumn("rate")
      val total: Column.OfLong = longColumn("total")
      val since: Column.OfTick = tickColumn("since")
      val latest: Column.OfEntityId = entityColumn("latest")
      val open: Column.OfBoolean = booleanColumn("open")
      val score: Column.OfInt = intColumn("score", ColumnWriter.Systems)

      override def update(context: EntityContext.Update): WakeRequest = {
        context.set(count, context.get(count) + 1)
        context.set(since, context.tick)
        val home = context.self
        val lifespan = 1 + context.random(Lifespan).nextInt(4)
        context.spawn(Ant, WakeRequest.at(Tick(context.tick.value + 1L))) { ant =>
          ant.set(Ant.home, home)
          ant.set(Ant.left, lifespan)
        }
        WakeRequest.at(Tick(context.tick.value + 3L))
      }

      override def receive(context: EntityContext.Receive, source: EntityId, message: Message): Unit =
        message match {
          case Return(amount) =>
            context.set(total, context.get(total) + amount)
            context.set(latest, source)
            context.set(open, !context.get(open))
            context.set(rate, context.get(rate) + Fixed.ratio(1, 4))
        }
    }

    object Ant extends EntityType(name = "colony.ant", phase = Phase.Walkers) {
      val home: Column.OfEntityId = entityColumn("home")
      val left: Column.OfInt = intColumn("left")

      override def update(context: EntityContext.Update): WakeRequest = {
        val remaining = context.get(left) - 1
        if (remaining > 0) {
          context.set(left, remaining)
          WakeRequest.at(Tick(context.tick.value + 1L))
        } else {
          context.send(context.get(home), Return(context.self.index))
          context.despawn()
          WakeRequest.Never
        }
      }
    }

    object Tally extends SimulationSystem[Unit](name = "colony.tally", stage = SystemStage.End, cadence = 4L, offset = 1L) {
      override def compute(context: SystemView.Compute): Unit = ()

      override def commit(context: SystemView.Commit, result: Unit): Unit =
        context.foreach(Nest)(nest => context.set(Nest.score, nest, context.get(Nest.total, nest).toInt * 10))
    }

    override val id: ModuleId = ModuleId("colony")
    override val apiVersion: Int = EngineApi.Version
    override val schemaVersion: Int = 1
    override val behaviorVersion: Int = 1
    override val entityTypes: Seq[EntityType] = Seq(Nest, Ant)
    override val systems: Seq[SimulationSystem[?]] = Seq(Tally)
    override val eventHandlers: Seq[EventHandler] = Seq.empty
    override val actionHandlers: Seq[ActionHandler] = Seq.empty
    override val randomPurposes: Seq[RandomPurpose] = Seq(Lifespan)
    override val migrations: Seq[ModuleMigration] = Seq.empty

    override def initialize(context: SystemView.Setup): Unit = {
      val nest = context.spawn(Nest, WakeRequest.at(Tick(2L)))(_.set(Nest.rate, Fixed.ratio(1, 2)))
      context.spawn(Ant, WakeRequest.at(Tick(1L))) { ant =>
        ant.set(Ant.home, nest)
        ant.set(Ant.left, 1)
      }: Unit
    }
  }
}
