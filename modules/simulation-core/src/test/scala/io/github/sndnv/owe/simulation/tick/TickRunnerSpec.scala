package io.github.sndnv.owe.simulation.tick

import io.github.sndnv.owe.api.core.Fixed
import io.github.sndnv.owe.api.core.SpaceId
import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.entity.EntityContext
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.entity.SpawnContext
import io.github.sndnv.owe.api.entity.WakeRequest
import io.github.sndnv.owe.api.random.RandomPurpose
import io.github.sndnv.owe.simulation.random.PhiloxRandomStream
import io.github.sndnv.owe.simulation.tick.RunnerFixture.Note
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class TickRunnerSpec extends AnyFlatSpec with Matchers {
  "A TickRunner" should "update active entities by phase, then by type registration order, then by ID" in {
    val fixture = RunnerFixture()
    import fixture.Ground
    import fixture.House
    import fixture.Shop
    import fixture.Walker
    import fixture.create
    import fixture.runTicks
    import fixture.trace

    create(Walker)
    create(House)
    create(Ground)
    create(Shop)
    create(House)

    runTicks(0 until 1)

    trace.toList shouldBe List(
      "update 0 ground 2",
      "update 0 house 1",
      "update 0 house 4",
      "update 0 shop 3",
      "update 0 walker 0"
    )
  }

  it should "apply the wake requests returned by updates" in {
    val fixture = RunnerFixture()
    import fixture.House
    import fixture.Shop
    import fixture.create
    import fixture.onUpdate
    import fixture.runTicks
    import fixture.trace

    onUpdate =
      (entityType, context) => if (entityType == House) WakeRequest.at(Tick(context.tick.value + 2L)) else WakeRequest.OnMessage

    create(House)
    create(Shop)

    runTicks(0 until 5)

    trace.toList shouldBe List("update 0 house 0", "update 0 shop 1", "update 2 house 0", "update 4 house 0")
  }

  it should "deliver messages after all updates, by target, then source, then sequence" in {
    val fixture = RunnerFixture()
    import fixture.Ground
    import fixture.House
    import fixture.Shop
    import fixture.Walker
    import fixture.create
    import fixture.onUpdate
    import fixture.runTicks
    import fixture.trace

    val ground = create(Ground)
    val house = create(House)
    val shop = create(Shop)
    create(Walker)

    onUpdate = (entityType, context) => {
      if (context.tick.value == 0L)
        entityType match {
          case Ground =>
            context.send(shop, Note("g1"))
            context.send(house, Note("g2"))
          case House =>
            context.send(ground, Note("h"))
          case Walker =>
            context.send(house, Note("w1"))
            context.send(house, Note("w2"))
          case _ => ()
        }
      WakeRequest.OnMessage
    }

    runTicks(0 until 2)

    trace.toList shouldBe List(
      "update 0 ground 0",
      "update 0 house 1",
      "update 0 shop 2",
      "update 0 walker 3",
      "receive 0 ground 0 from 1: Note(h)",
      "receive 0 house 1 from 0: Note(g2)",
      "receive 0 house 1 from 3: Note(w1)",
      "receive 0 house 1 from 3: Note(w2)",
      "receive 0 shop 2 from 0: Note(g1)",
      "update 1 ground 0",
      "update 1 house 1",
      "update 1 shop 2"
    )
  }

  it should "drop messages to entities that are not alive" in {
    val fixture = RunnerFixture()
    import fixture.House
    import fixture.create
    import fixture.onUpdate
    import fixture.runTicks
    import fixture.trace

    create(House)
    onUpdate = (_, context) => {
      context.send(EntityId(index = 99, generation = 0), Note("lost"))
      WakeRequest.Never
    }

    runTicks(0 until 2)

    trace.toList shouldBe List("update 0 house 0")
  }

  it should "reject messages to entities that do not receive them" in {
    val fixture = RunnerFixture()
    import fixture.House
    import fixture.Silent
    import fixture.create
    import fixture.onUpdate
    import fixture.runTicks

    create(House)
    val silent = create(Silent, WakeRequest.Never)
    onUpdate = (_, context) => {
      context.send(silent, Note("ignored"))
      WakeRequest.Never
    }

    an[IllegalStateException] should be thrownBy runTicks(0 until 1)
  }

  it should "reject messages to entities in other spaces" in {
    val fixture = RunnerFixture()
    import fixture.House
    import fixture.create
    import fixture.onUpdate
    import fixture.runTicks
    import fixture.store

    create(House)
    val remote = store.spawn(House, SpaceId(1))
    onUpdate = (_, context) => {
      context.send(remote, Note("remote"))
      WakeRequest.Never
    }

    an[IllegalArgumentException] should be thrownBy runTicks(0 until 1)
  }

  it should "reject reads of entities in other spaces" in {
    val reads = RunnerFixture()
    reads.create(reads.Ground)
    val remoteRead = reads.store.spawn(reads.House, SpaceId(1))
    reads.onUpdate = (_, context) => {
      reads.trace += context.get(reads.House.value, remoteRead).toString
      WakeRequest.Never
    }

    val checks = RunnerFixture()
    checks.create(checks.Ground)
    val remoteCheck = checks.store.spawn(checks.House, SpaceId(1))
    checks.onUpdate = (_, context) => {
      checks.trace += s"alive ${context.isAlive(remoteCheck)}"
      WakeRequest.Never
    }

    an[IllegalArgumentException] should be thrownBy reads.runTicks(0 until 1)
    checks.runTicks(0 until 1)
    checks.trace.filter(_.startsWith("alive")).toList shouldBe List("alive false")
  }

  it should "spawn entities at the end of each phase, by source, then sequence" in {
    val fixture = RunnerFixture()
    import fixture.Ground
    import fixture.House
    import fixture.Shop
    import fixture.Walker
    import fixture.create
    import fixture.onUpdate
    import fixture.runTicks
    import fixture.space
    import fixture.store
    import fixture.trace

    create(Ground)
    create(Shop)
    create(House)

    onUpdate = (entityType, context) => {
      if (entityType != Walker) {
        val origin = context.self.index
        (1 to 2).foreach { offspring =>
          context.spawn(Walker, WakeRequest.at(Tick(1L)))(walker => walker.set(Walker.value, origin * 10 + offspring))
        }
      }
      WakeRequest.Never
    }

    runTicks(0 until 1)

    val spawned = (3 to 8).map(index => EntityId(index = index, generation = 0))
    spawned.map(store.get(Walker.value, _)) shouldBe List(1, 2, 11, 12, 21, 22)
    spawned.map(store.spaceOf) shouldBe List.fill(6)(space)

    trace.clear()
    runTicks(1 until 2)

    trace.toList shouldBe spawned.map(id => s"update 1 walker ${id.index}")
  }

  it should "apply deaths at the end of phase 4, after delivering messages to dying entities" in {
    val fixture = RunnerFixture()
    import fixture.House
    import fixture.Shop
    import fixture.Walker
    import fixture.create
    import fixture.onReceive
    import fixture.onUpdate
    import fixture.runTicks
    import fixture.store
    import fixture.trace

    val house = create(House)
    val shop = create(Shop, WakeRequest.Never)
    val walker = create(Walker)

    onUpdate = (entityType, context) =>
      entityType match {
        case House =>
          context.send(walker, Note("bye"))
          context.send(shop, Note("close"))
          WakeRequest.Never
        case _ =>
          context.despawn()
          WakeRequest.at(Tick(1L))
      }
    onReceive = (_, context, _, _) => context.despawn()

    runTicks(0 until 2)

    trace.toList shouldBe List(
      "update 0 house 0",
      "update 0 walker 2",
      "receive 0 shop 1 from 0: Note(close)",
      "receive 0 walker 2 from 0: Note(bye)"
    )
    store.isAlive(house) shouldBe true
    store.isAlive(shop) shouldBe false
    store.isAlive(walker) shouldBe false
    create(Walker, WakeRequest.Never) shouldBe EntityId(index = 2, generation = 1)
  }

  it should "let updates read and write all column kinds of their entity" in {
    val fixture = RunnerFixture()
    import fixture.Depot
    import fixture.create
    import fixture.onUpdate
    import fixture.runTicks
    import fixture.store
    import fixture.trace

    val depot = create(Depot)
    onUpdate = (_, context) => {
      context.set(Depot.count, 1)
      context.set(Depot.rate, Fixed.ratio(1, 2))
      context.set(Depot.total, 3L)
      context.set(Depot.since, Tick(4L))
      context.set(Depot.owner, context.self)
      context.set(Depot.open, true)
      trace += List(
        context.get(Depot.count),
        context.get(Depot.rate).raw,
        context.get(Depot.total),
        context.get(Depot.since).value,
        context.get(Depot.owner).index,
        context.get(Depot.open)
      ).mkString(" ")
      WakeRequest.Never
    }

    runTicks(0 until 1)

    trace.toList shouldBe List("1 32768 3 4 0 true")
    store.get(Depot.owner, depot) shouldBe depot
  }

  it should "let updates read entities of other phases" in {
    val fixture = RunnerFixture()
    import fixture.Depot
    import fixture.House
    import fixture.create
    import fixture.onUpdate
    import fixture.runTicks
    import fixture.store
    import fixture.trace

    val depot = create(Depot, WakeRequest.Never)
    create(House)
    store.set(column = Depot.count, id = depot, value = 5)
    store.set(column = Depot.rate, id = depot, value = Fixed.fromInt(6))
    store.set(column = Depot.total, id = depot, value = 7L)
    store.set(column = Depot.since, id = depot, value = Tick(8L))
    store.set(column = Depot.owner, id = depot, value = depot)
    store.set(column = Depot.open, id = depot, value = true)

    onUpdate = (_, context) => {
      context.set(House.value, 9)
      trace += List(
        context.get(Depot.count, depot),
        context.get(Depot.rate, depot).toInt,
        context.get(Depot.total, depot),
        context.get(Depot.since, depot).value,
        context.get(Depot.owner, depot).index,
        context.get(Depot.open, depot),
        context.get(House.value, context.self),
        context.isAlive(depot)
      ).mkString(" ")
      WakeRequest.Never
    }

    runTicks(0 until 1)

    trace.toList shouldBe List("update 0 house 1", "5 6 7 8 0 true 9 true")
  }

  it should "reject updates reading other entities of the same phase" in {
    val fixture = RunnerFixture()
    import fixture.House
    import fixture.Shop
    import fixture.create
    import fixture.onUpdate
    import fixture.runTicks

    val house = create(House)
    create(Shop)
    onUpdate = (entityType, context) => {
      if (entityType == Shop) context.set(Shop.value, context.get(House.value, house))
      WakeRequest.Never
    }

    an[IllegalArgumentException] should be thrownBy runTicks(0 until 1)
  }

  it should "let spawned entities be initialized with all column kinds" in {
    val fixture = RunnerFixture()
    import fixture.Depot
    import fixture.House
    import fixture.create
    import fixture.onUpdate
    import fixture.runTicks
    import fixture.store

    create(House)
    onUpdate = (_, context) => {
      val origin = context.self
      context.spawn(Depot, WakeRequest.Never) { depot =>
        depot.set(Depot.count, 1)
        depot.set(Depot.rate, Fixed.fromInt(2))
        depot.set(Depot.total, 3L)
        depot.set(Depot.since, Tick(4L))
        depot.set(Depot.owner, origin)
        depot.set(Depot.open, true)
      }
      WakeRequest.Never
    }

    runTicks(0 until 1)

    val depot = EntityId(index = 1, generation = 0)
    store.get(Depot.count, depot) shouldBe 1
    store.get(Depot.rate, depot) shouldBe Fixed.fromInt(2)
    store.get(Depot.total, depot) shouldBe 3L
    store.get(Depot.since, depot) shouldBe Tick(4L)
    store.get(Depot.owner, depot) shouldBe EntityId(index = 0, generation = 0)
    store.get(Depot.open, depot) shouldBe true
  }

  it should "provide random streams that continue within a callback and differ between updates and receives" in {
    val fixture = RunnerFixture(seed = 3L)
    import fixture.House
    import fixture.create
    import fixture.onReceive
    import fixture.onUpdate
    import fixture.runTicks
    import fixture.trace

    val purpose = RandomPurpose("test-purpose")
    val house = create(House)
    onUpdate = (_, context) => {
      trace += s"random ${context.random(purpose).nextLong()} ${context.random(purpose).nextLong()}"
      context.send(context.self, Note("self"))
      WakeRequest.Never
    }
    onReceive = (_, context, _, _) => trace += s"random ${context.random(purpose).nextLong()}"

    runTicks(0 until 1)

    val updateStream = PhiloxRandomStream(seed = 3L, tick = Tick(0L), subject = house.value, stage = 0, purpose = purpose)
    val receiveStream = PhiloxRandomStream(seed = 3L, tick = Tick(0L), subject = house.value, stage = 1, purpose = purpose)

    trace.filter(_.startsWith("random")).toList shouldBe List(
      s"random ${updateStream.nextLong()} ${updateStream.nextLong()}",
      s"random ${receiveStream.nextLong()}"
    )
  }

  it should "provide the tick, space and entity of each callback" in {
    val fixture = RunnerFixture()
    import fixture.House
    import fixture.create
    import fixture.onReceive
    import fixture.onUpdate
    import fixture.runTicks
    import fixture.trace

    create(House, WakeRequest.at(Tick(0L)))
    onUpdate = (_, context) => {
      trace += s"context ${context.tick.value} ${context.space.value} ${context.self.index}"
      context.send(context.self, Note("self"))
      WakeRequest.Never
    }
    onReceive = (_, context, _, _) => trace += s"context ${context.tick.value} ${context.space.value} ${context.self.index}"

    runTicks(0 until 1)

    trace.filter(_.startsWith("context")).toList shouldBe List("context 0 0 0", "context 0 0 0")
  }

  it should "reject contexts used outside of their callbacks" in {
    val fixture = RunnerFixture()
    import fixture.House
    import fixture.Walker
    import fixture.create
    import fixture.onReceive
    import fixture.onUpdate
    import fixture.runTicks

    var update: Option[EntityContext.Update] = None
    var receive: Option[EntityContext.Receive] = None
    var spawn: Option[SpawnContext] = None

    create(House)
    onUpdate = (_, context) => {
      update = Some(context)
      context.send(context.self, Note("self"))
      context.spawn(Walker, WakeRequest.Never)(spawned => spawn = Some(spawned))
      WakeRequest.Never
    }
    onReceive = (_, context, _, _) => receive = Some(context)

    runTicks(0 until 1)

    an[IllegalStateException] should be thrownBy update.map(_.self)
    an[IllegalStateException] should be thrownBy update.map(_.tick)
    an[IllegalStateException] should be thrownBy update.map(_.space)
    an[IllegalStateException] should be thrownBy update.map(_.isAlive(EntityId.Empty))
    an[IllegalStateException] should be thrownBy update.map(_.random(RandomPurpose("test-purpose")))
    an[IllegalStateException] should be thrownBy update.map(_.despawn())
    an[IllegalStateException] should be thrownBy update.map(_.log.info("late"))
    an[IllegalStateException] should be thrownBy receive.map(_.self)
    an[IllegalStateException] should be thrownBy spawn.map(_.self)
  }

  it should "reject spawn initializers that use the context of the spawning entity" in {
    val fixture = RunnerFixture()
    import fixture.House
    import fixture.Walker
    import fixture.create
    import fixture.onUpdate
    import fixture.runTicks

    create(House)
    onUpdate = (_, context) => {
      context.spawn(Walker, WakeRequest.Never)(walker => walker.set(Walker.peer, context.self))
      WakeRequest.Never
    }

    an[IllegalStateException] should be thrownBy runTicks(0 until 1)
  }

  it should "reject invalid partition counts" in {
    val fixture = RunnerFixture()

    an[IllegalArgumentException] should be thrownBy TickRunner(
      registry = fixture.registry,
      store = fixture.store,
      scheduler = fixture.scheduler,
      space = fixture.space,
      seed = 1L,
      partitions = 0
    )
  }
}
