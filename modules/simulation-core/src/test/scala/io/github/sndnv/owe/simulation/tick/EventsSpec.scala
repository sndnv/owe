package io.github.sndnv.owe.simulation.tick

import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.entity.WakeRequest
import io.github.sndnv.owe.api.system.SystemStage
import io.github.sndnv.owe.simulation.tick.RunnerFixture.Note
import io.github.sndnv.owe.simulation.tick.RunnerFixture.Signal
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class EventsSpec extends AnyFlatSpec with Matchers {
  "A TickRunner" should "flush events after End systems, in emission order, to handlers in registration order" in {
    val fixture = RunnerFixture()
    import fixture.Ground
    import fixture.House
    import fixture.TestHandler
    import fixture.TestSystem
    import fixture.Walker
    import fixture.create
    import fixture.handlers
    import fixture.onReceive
    import fixture.onUpdate
    import fixture.runTicks
    import fixture.systems
    import fixture.trace

    create(Ground)
    val house = create(House)
    create(House)
    create(Walker)
    systems = Seq(
      TestSystem("start", SystemStage.Start)(_.emit(Signal("start"))),
      TestSystem("terrain", SystemStage.AfterTerrain)(_.emit(Signal("after-terrain"))),
      TestSystem("end", SystemStage.End)(_.emit(Signal("end")))
    )
    handlers = Seq(TestHandler("first")(), TestHandler("second")())
    onUpdate = (entityType, context) => {
      if (entityType == Walker) context.send(house, Note("hi"))
      context.emit(Signal(s"${entityType.name} ${context.self.index} a"))
      context.emit(Signal(s"${entityType.name} ${context.self.index} b"))
      WakeRequest.Never
    }
    onReceive = (_, context, _, _) => {
      context.emit(Signal(s"receive ${context.self.index} a"))
      context.emit(Signal(s"receive ${context.self.index} b"))
    }

    runTicks(0 until 1)

    val events = List(
      "start",
      "ground 0 a",
      "ground 0 b",
      "after-terrain",
      "house 1 a",
      "house 1 b",
      "house 2 a",
      "house 2 b",
      "walker 3 a",
      "walker 3 b",
      "receive 1 a",
      "receive 1 b",
      "end"
    )
    trace.filter(_.startsWith("handle")).toList shouldBe events.flatMap { event =>
      List(s"handle first 0: Signal($event)", s"handle second 0: Signal($event)")
    }
  }

  it should "process events emitted by handlers breadth-first, up to the maximum depth" in {
    val fixture = RunnerFixture()
    import fixture.TestHandler
    import fixture.TestSystem
    import fixture.handlers
    import fixture.runTicks
    import fixture.systems
    import fixture.trace

    systems = Seq(TestSystem("source", SystemStage.End) { context =>
      context.emit(Signal("1"))
      context.emit(Signal("other"))
    })
    handlers = Seq(TestHandler("chain") { (context, event) =>
      event match {
        case Signal(depth) if depth != "other" && depth.toInt < 8 => context.emit(Signal((depth.toInt + 1).toString))
        case _                                                    => ()
      }
    })

    runTicks(0 until 1)

    trace.filter(_.startsWith("handle")).toList shouldBe ("1" :: "other" :: (2 to 8).map(_.toString).toList).map { event =>
      s"handle chain 0: Signal($event)"
    }
  }

  it should "reject events beyond the maximum depth" in {
    val fixture = RunnerFixture()
    import fixture.TestHandler
    import fixture.TestSystem
    import fixture.handlers
    import fixture.runTicks
    import fixture.systems
    import fixture.trace

    systems = Seq(TestSystem("source", SystemStage.End)(_.emit(Signal("1"))))
    handlers = Seq(TestHandler("endless") { (context, event) =>
      event match {
        case Signal(depth) => context.emit(Signal((depth.toInt + 1).toString))
        case _             => ()
      }
    })

    an[IllegalStateException] should be thrownBy runTicks(0 until 1)
    trace.count(_.startsWith("handle")) shouldBe 8
  }

  it should "let handlers write system-owned columns, spawn, despawn and wake entities" in {
    val fixture = RunnerFixture()
    import fixture.House
    import fixture.Shop
    import fixture.TestHandler
    import fixture.TestSystem
    import fixture.Walker
    import fixture.create
    import fixture.handlers
    import fixture.runTicks
    import fixture.store
    import fixture.systems
    import fixture.trace

    val house = create(House, WakeRequest.Never)
    val shop = create(Shop, WakeRequest.Never)
    systems = Seq(TestSystem("source", SystemStage.End)(context => if (context.tick.value == 0L) context.emit(Signal("go"))))
    handlers = Seq(TestHandler("worker") { (context, _) =>
      context.set(column = House.score, entity = house, value = 9)
      context.wake(house)
      context.despawn(shop)
      val walker = context.spawn(Walker, WakeRequest.at(Tick(1L)))(_ => ())
      trace += s"spawned ${walker.index} ${context.isAlive(shop)}"
    })

    runTicks(0 until 2)

    trace.toList shouldBe List(
      "system source@0",
      "handle worker 0: Signal(go)",
      "spawned 2 true",
      "update 1 house 0",
      "update 1 walker 2",
      "system source@1"
    )
    store.get(House.score, house) shouldBe 9
    store.isAlive(shop) shouldBe false
  }
}
