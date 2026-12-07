package io.github.sndnv.owe.simulation.tick

import io.github.sndnv.owe.api.core.SpaceId
import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.entity.WakeRequest
import io.github.sndnv.owe.api.log.LogLevel
import io.github.sndnv.owe.api.system.SystemStage
import io.github.sndnv.owe.simulation.log.LogSink
import io.github.sndnv.owe.simulation.tick.RunnerFixture.Note
import io.github.sndnv.owe.simulation.tick.RunnerFixture.Signal
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.mutable

class ObservabilitySpec extends AnyFlatSpec with Matchers {
  "A TickRunner" should "report every stage of a tick with its count" in {
    val fixture = RunnerFixture()
    import fixture.House
    import fixture.Shop
    import fixture.TestHandler
    import fixture.TestSystem
    import fixture.create
    import fixture.handlers
    import fixture.onUpdate
    import fixture.runner
    import fixture.systems
    val observed = mutable.ListBuffer.empty[String]
    create(House): Unit
    val shop = create(Shop, WakeRequest.OnMessage)
    onUpdate = (entityType, context) => {
      if (entityType eq House) {
        context.send(shop, Note("order"))
        context.emit(Signal("built"))
      }
      WakeRequest.Never
    }
    systems = Seq(TestSystem("opening", SystemStage.Start)(), TestSystem("closing", SystemStage.End)())
    handlers = Seq(TestHandler("statistics")())

    runner.run(
      Tick(0L),
      new TickObserver {
        override def started(space: SpaceId, stage: TickStage): Unit = observed += s"$stage"

        override def finished(space: SpaceId, stage: TickStage, count: Int): Unit = observed += s"$stage ${space.value} $count"
      }
    )

    val counts = Map(
      TickStage.Activation -> 1,
      TickStage.StartSystems -> 1,
      TickStage.BuildingsUpdate -> 1,
      TickStage.Delivery -> 1,
      TickStage.EndSystems -> 1,
      TickStage.Events -> 1
    )
    observed.toList shouldBe TickStage.values.toList.flatMap(stage => List(s"$stage", s"$stage 0 ${counts.getOrElse(stage, 0)}"))
  }

  it should "log from entities, systems and handlers with their tick, space and entity" in {
    val fixture = RunnerFixture()
    import fixture.House
    import fixture.Shop
    import fixture.TestHandler
    import fixture.TestSystem
    import fixture.create
    import fixture.handlers
    import fixture.onReceive
    import fixture.onUpdate
    import fixture.runner
    import fixture.sink
    import fixture.systems
    val written = mutable.ListBuffer.empty[String]
    var evaluated = 0
    def counted(message: String): String = {
      evaluated += 1
      message
    }
    sink = new LogSink {
      override def enabled(level: LogLevel): Boolean = level != LogLevel.Trace

      override def write(level: LogLevel, tick: Tick, space: SpaceId, entity: EntityId, message: String): Unit =
        written += s"$level ${tick.value} ${space.value} ${entity.value} $message"
    }
    val house = create(House)
    val shop = create(Shop, WakeRequest.OnMessage)
    onUpdate = (entityType, context) => {
      if (entityType eq House) {
        context.log.info("updated")
        context.log.trace(counted("hidden"))
        context.send(shop, Note("order"))
        context.emit(Signal("built"))
      }
      WakeRequest.Never
    }
    onReceive = (_, context, _, _) => context.log.warning("received")
    systems = Seq(TestSystem("opening", SystemStage.Start)(_.log.error("committed")))
    handlers = Seq(TestHandler("statistics")((context, _) => context.log.debug("handled")))

    runner.run(Tick(0L))

    written.toList shouldBe List(
      "Error 0 0 -1 committed",
      s"Info 0 0 ${house.value} updated",
      s"Warning 0 0 ${shop.value} received",
      "Debug 0 0 -1 handled"
    )
    evaluated shouldBe 0
  }

  "The silent log sink" should "ignore everything" in {
    LogLevel.values.map(LogSink.Silent.enabled).distinct shouldBe Array(false)
    noException should be thrownBy LogSink.Silent.write(
      level = LogLevel.Error,
      tick = Tick(0L),
      space = SpaceId(0),
      entity = EntityId.Empty,
      message = "ignored"
    )
  }
}
