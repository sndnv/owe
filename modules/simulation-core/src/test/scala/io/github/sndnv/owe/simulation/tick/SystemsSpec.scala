package io.github.sndnv.owe.simulation.tick

import io.github.sndnv.owe.api.core.Fixed
import io.github.sndnv.owe.api.core.SpaceId
import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.entity.WakeRequest
import io.github.sndnv.owe.api.random.RandomPurpose
import io.github.sndnv.owe.api.system.SimulationSystem
import io.github.sndnv.owe.api.system.SystemStage
import io.github.sndnv.owe.api.system.SystemView
import io.github.sndnv.owe.simulation.random.PhiloxRandomStream
import io.github.sndnv.owe.simulation.tick.RunnerFixture.Note
import io.github.sndnv.owe.simulation.tick.RunnerFixture.Signal
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.mutable

class SystemsSpec extends AnyFlatSpec with Matchers {
  "A TickRunner" should "run systems at their stage, around the phases" in {
    val fixture = RunnerFixture()
    import fixture.Ground
    import fixture.House
    import fixture.TestSystem
    import fixture.Walker
    import fixture.create
    import fixture.onUpdate
    import fixture.runTicks
    import fixture.systems
    import fixture.trace

    systems = SystemStage.values.toSeq.map(stage => TestSystem(stage.toString, stage)())
    create(Ground)
    val house = create(House)
    create(Walker)
    onUpdate = (entityType, context) => {
      if (entityType == Walker) context.send(house, Note("hi"))
      WakeRequest.Never
    }

    runTicks(0 until 1)

    trace.toList shouldBe List(
      "system Start@0",
      "update 0 ground 0",
      "system AfterTerrain@0",
      "update 0 house 1",
      "system AfterBuildings@0",
      "update 0 walker 2",
      "system AfterWalkers@0",
      "receive 0 house 1 from 2: Note(hi)",
      "system End@0"
    )
  }

  it should "run due systems by cadence and offset, in registration order" in {
    val fixture = RunnerFixture()
    import fixture.TestSystem
    import fixture.runTicks
    import fixture.systems
    import fixture.trace

    systems = Seq(
      TestSystem(systemName = "b", systemStage = SystemStage.End, systemCadence = 3L, systemOffset = 1L)(),
      TestSystem(systemName = "a", systemStage = SystemStage.End, systemCadence = 2L, systemOffset = 1L)()
    )

    runTicks(0 until 8)

    trace.toList shouldBe List("system b@1", "system a@1", "system a@3", "system b@4", "system a@5", "system b@7", "system a@7")
  }

  it should "provide random streams to compute, per system, continuing within a call" in {
    val fixture = RunnerFixture(seed = 5L)
    import fixture.TestSystem
    import fixture.runTicks
    import fixture.systems
    import fixture.trace

    val purpose = RandomPurpose("test-purpose")
    systems = Seq(
      TestSystem("first", SystemStage.End)(),
      new SimulationSystem[(Long, Long)](name = "random", stage = SystemStage.End, cadence = 1L, offset = 0L) {
        override def compute(context: SystemView.Compute): (Long, Long) =
          (context.random(purpose).nextLong(), context.random(purpose).nextLong())

        override def commit(context: SystemView.Commit, result: (Long, Long)): Unit =
          trace += s"random ${result._1} ${result._2}"
      }
    )

    runTicks(0 until 1)

    val expected = PhiloxRandomStream(seed = 5L, tick = Tick(0L), subject = 1L, stage = 2, purpose = purpose)
    trace.filter(_.startsWith("random")).toList shouldBe List(s"random ${expected.nextLong()} ${expected.nextLong()}")
  }

  it should "let systems iterate, count and read the entities of their space, in index order" in {
    val fixture = RunnerFixture()
    import fixture.House
    import fixture.Shop
    import fixture.TestSystem
    import fixture.create
    import fixture.runTicks
    import fixture.scheduler
    import fixture.store
    import fixture.systems
    import fixture.trace

    val first = create(House, WakeRequest.Never)
    val remote = store.spawn(House, SpaceId(1))
    val second = create(House, WakeRequest.Never)
    val removed = create(House, WakeRequest.Never)
    create(Shop, WakeRequest.Never)
    scheduler.cancel(removed)
    store.despawn(removed)
    store.set(column = House.value, id = first, value = 3)
    store.set(column = House.value, id = second, value = 4)

    systems = Seq(TestSystem("census", SystemStage.End) { context =>
      val houses = mutable.ListBuffer.empty[EntityId]
      context.foreach(House)(houses += _)
      trace += List(
        houses.map(_.index).mkString(","),
        context.count(House),
        houses.map(context.get(House.value, _)).mkString(","),
        context.isAlive(first),
        context.isAlive(remote),
        context.isAlive(removed),
        context.space.value
      ).mkString(" ")
    })

    runTicks(0 until 1)

    trace.toList shouldBe List("system census@0", "0,2 2 3,4 true false false 0")
  }

  it should "let systems read all column kinds and write all kinds of system-owned columns" in {
    val fixture = RunnerFixture()
    import fixture.Depot
    import fixture.Ledger
    import fixture.TestSystem
    import fixture.create
    import fixture.runTicks
    import fixture.store
    import fixture.systems

    val ledger = create(Ledger, WakeRequest.Never)
    val depot = create(Depot, WakeRequest.Never)
    store.set(column = Depot.count, id = depot, value = 1)
    store.set(column = Depot.rate, id = depot, value = Fixed.ratio(1, 2))
    store.set(column = Depot.total, id = depot, value = 3L)
    store.set(column = Depot.since, id = depot, value = Tick(4L))
    store.set(column = Depot.owner, id = depot, value = ledger)
    store.set(column = Depot.open, id = depot, value = true)

    systems = Seq(TestSystem("bookkeeping", SystemStage.End) { context =>
      context.set(column = Ledger.count, entity = ledger, value = context.get(Depot.count, depot) + 1)
      context.set(column = Ledger.rate, entity = ledger, value = context.get(Depot.rate, depot))
      context.set(column = Ledger.total, entity = ledger, value = context.get(Depot.total, depot))
      context.set(column = Ledger.since, entity = ledger, value = context.get(Depot.since, depot))
      context.set(column = Ledger.owner, entity = ledger, value = context.get(Depot.owner, depot))
      context.set(column = Ledger.open, entity = ledger, value = context.get(Depot.open, depot))
    })

    runTicks(0 until 1)

    store.get(Ledger.count, ledger) shouldBe 2
    store.get(Ledger.rate, ledger) shouldBe Fixed.ratio(1, 2)
    store.get(Ledger.total, ledger) shouldBe 3L
    store.get(Ledger.since, ledger) shouldBe Tick(4L)
    store.get(Ledger.owner, ledger) shouldBe ledger
    store.get(Ledger.open, ledger) shouldBe true
  }

  it should "reject systems writing columns that are written by entities" in {
    val fixture = RunnerFixture()
    import fixture.House
    import fixture.TestSystem
    import fixture.create
    import fixture.runTicks
    import fixture.systems

    val house = create(House, WakeRequest.Never)
    systems = Seq(TestSystem("intruder", SystemStage.End)(_.set(column = House.value, entity = house, value = 1)))

    an[IllegalArgumentException] should be thrownBy runTicks(0 until 1)
  }

  it should "reject entities writing columns that are written by systems" in {
    val fixture = RunnerFixture()
    import fixture.House
    import fixture.create
    import fixture.onUpdate
    import fixture.runTicks

    create(House)
    onUpdate = (_, context) => {
      context.set(House.score, 1)
      WakeRequest.Never
    }

    an[IllegalArgumentException] should be thrownBy runTicks(0 until 1)
  }

  it should "let entities read system-owned columns of entities in the same phase" in {
    val fixture = RunnerFixture()
    import fixture.House
    import fixture.Shop
    import fixture.TestSystem
    import fixture.create
    import fixture.onUpdate
    import fixture.runTicks
    import fixture.systems
    import fixture.trace

    val house = create(House)
    create(Shop)
    systems = Seq(TestSystem("scoring", SystemStage.Start)(_.set(column = House.score, entity = house, value = 7)))
    onUpdate = (entityType, context) => {
      if (entityType == Shop) trace += s"score ${context.get(House.score, house)} ${context.get(Shop.score)}"
      WakeRequest.Never
    }

    runTicks(0 until 1)

    trace.filter(_.startsWith("score")).toList shouldBe List("score 7 0")
  }

  it should "spawn entities immediately" in {
    val fixture = RunnerFixture()
    import fixture.TestSystem
    import fixture.Walker
    import fixture.runTicks
    import fixture.systems
    import fixture.trace

    systems = Seq(TestSystem("immigration", SystemStage.Start) { context =>
      if (context.tick.value == 0L) {
        val walker = context.spawn(Walker, WakeRequest.at(Tick(1L)))(_.set(Walker.value, 5))
        trace += s"spawned ${walker.index} ${context.isAlive(walker)} ${context.get(Walker.value, walker)}"
      }
    })

    runTicks(0 until 2)

    trace.toList shouldBe List("system immigration@0", "spawned 0 true 5", "system immigration@1", "update 1 walker 0")
  }

  it should "despawn entities at the next deaths step" in {
    val fixture = RunnerFixture()
    import fixture.House
    import fixture.Shop
    import fixture.TestHandler
    import fixture.TestSystem
    import fixture.create
    import fixture.handlers
    import fixture.runTicks
    import fixture.store
    import fixture.systems
    import fixture.trace

    val house = create(House)
    val shop = create(Shop, WakeRequest.Never)
    systems = Seq(
      TestSystem("early", SystemStage.AfterTerrain)(context => context.despawn(house)),
      TestSystem("late", SystemStage.End) { context =>
        context.despawn(shop)
        context.emit(Signal("late"))
      }
    )
    handlers = Seq(TestHandler("check")((context, _) => trace += s"alive ${context.isAlive(house)} ${context.isAlive(shop)}"))

    runTicks(0 until 1)

    trace.toList shouldBe List(
      "system early@0",
      "update 0 house 0",
      "system late@0",
      "handle check 0: Signal(late)",
      "alive false true"
    )
    store.isAlive(house) shouldBe false
    store.isAlive(shop) shouldBe false
  }

  it should "wake entities so that they update on the next tick" in {
    val fixture = RunnerFixture()
    import fixture.House
    import fixture.TestSystem
    import fixture.create
    import fixture.runTicks
    import fixture.systems
    import fixture.trace

    val house = create(House, WakeRequest.Never)
    systems = Seq(TestSystem("alarm", SystemStage.End)(context => if (context.tick.value == 0L) context.wake(house)))

    runTicks(0 until 3)

    trace.toList shouldBe List("system alarm@0", "update 1 house 0", "system alarm@1", "system alarm@2")
  }

  it should "reject access to entities in other spaces" in {
    val reads = RunnerFixture()
    val remoteRead = reads.store.spawn(reads.House, SpaceId(1))
    reads.systems = Seq(reads.TestSystem("reader", SystemStage.End) { context =>
      reads.trace += context.get(reads.House.value, remoteRead).toString
    })

    val despawns = RunnerFixture()
    val remoteDespawn = despawns.store.spawn(despawns.House, SpaceId(1))
    despawns.systems = Seq(despawns.TestSystem("remover", SystemStage.End)(_.despawn(remoteDespawn)))

    val wakes = RunnerFixture()
    val remoteWake = wakes.store.spawn(wakes.House, SpaceId(1))
    wakes.systems = Seq(wakes.TestSystem("waker", SystemStage.End)(_.wake(remoteWake)))

    an[IllegalArgumentException] should be thrownBy reads.runTicks(0 until 1)
    an[IllegalArgumentException] should be thrownBy despawns.runTicks(0 until 1)
    an[IllegalArgumentException] should be thrownBy wakes.runTicks(0 until 1)
  }

  it should "reject spawns inside spawn initializers" in {
    val fixture = RunnerFixture()
    import fixture.House
    import fixture.TestSystem
    import fixture.Walker
    import fixture.runTicks
    import fixture.systems

    systems = Seq(TestSystem("nesting", SystemStage.End) { context =>
      context.spawn(House, WakeRequest.Never) { _ =>
        context.spawn(Walker, WakeRequest.Never)(_ => ()): Unit
      }: Unit
    })

    an[IllegalStateException] should be thrownBy runTicks(0 until 1)
  }

  it should "reject system contexts used outside of their callbacks" in {
    val fixture = RunnerFixture()
    import fixture.House
    import fixture.Walker
    import fixture.runTicks
    import fixture.systems

    var capturedCompute: Option[SystemView.Compute] = None
    var capturedCommit: Option[SystemView.Commit] = None
    systems = Seq(new SimulationSystem[Unit](name = "capturing", stage = SystemStage.End, cadence = 1L, offset = 0L) {
      override def compute(context: SystemView.Compute): Unit = capturedCompute = Some(context)

      override def commit(context: SystemView.Commit, result: Unit): Unit = capturedCommit = Some(context)
    })

    runTicks(0 until 1)

    an[IllegalStateException] should be thrownBy capturedCompute.map(_.tick)
    an[IllegalStateException] should be thrownBy capturedCompute.map(_.space)
    an[IllegalStateException] should be thrownBy capturedCompute.map(_.random(RandomPurpose("test-purpose")))
    an[IllegalStateException] should be thrownBy capturedCompute.map(_.isAlive(EntityId.Empty))
    an[IllegalStateException] should be thrownBy capturedCompute.map(_.count(House))
    an[IllegalStateException] should be thrownBy capturedCompute.map(_.foreach(House)(_ => ()))
    an[IllegalStateException] should be thrownBy capturedCompute.map(_.log.info("late"))
    an[IllegalStateException] should be thrownBy capturedCommit.map(_.spawn(Walker, WakeRequest.Never)(_ => ()))
    an[IllegalStateException] should be thrownBy capturedCommit.map(_.emit(Signal("late")))
  }

  it should "reject empty or duplicate system and handler names" in {
    val duplicateSystems = RunnerFixture()
    duplicateSystems.systems = Seq(
      duplicateSystems.TestSystem("same", SystemStage.End)(),
      duplicateSystems.TestSystem("same", SystemStage.Start)()
    )

    val emptySystem = RunnerFixture()
    emptySystem.systems = Seq(emptySystem.TestSystem("", SystemStage.End)())

    val duplicateHandlers = RunnerFixture()
    duplicateHandlers.handlers = Seq(duplicateHandlers.TestHandler("same")(), duplicateHandlers.TestHandler("same")())

    an[IllegalArgumentException] should be thrownBy duplicateSystems.runner
    an[IllegalArgumentException] should be thrownBy emptySystem.runner
    an[IllegalArgumentException] should be thrownBy duplicateHandlers.runner
  }
}
