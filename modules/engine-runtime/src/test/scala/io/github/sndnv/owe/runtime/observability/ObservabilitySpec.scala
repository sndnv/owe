package io.github.sndnv.owe.runtime.observability

import io.github.sndnv.owe.api.core.SpaceId
import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.input.InputAction
import io.github.sndnv.owe.api.input.InputResult
import io.github.sndnv.owe.api.input.PlayerId
import io.github.sndnv.owe.api.log.LogLevel
import io.github.sndnv.owe.game.testbed.TestbedActions
import io.github.sndnv.owe.game.testbed.TestbedModule
import io.github.sndnv.owe.runtime.loop.LoopListener
import io.github.sndnv.owe.runtime.loop.TickLoop
import io.github.sndnv.owe.runtime.save.SaveScenarios
import io.github.sndnv.owe.simulation.Simulation
import io.github.sndnv.owe.simulation.tick.TickStage
import jdk.jfr.Recording
import jdk.jfr.consumer.RecordingFile
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.nio.file.Files
import java.util.logging.Handler
import java.util.logging.Level
import java.util.logging.LogRecord
import java.util.logging.Logger
import scala.collection.mutable
import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*

class ObservabilitySpec extends AnyFlatSpec with Matchers {
  "A TickLoop" should "measure the inputs and every stage of each tick" in {
    var calls = 0L
    val collected = mutable.ListBuffer.empty[TickMetrics]
    val loop = TickLoop(
      initial = Simulation.create(
        module = TestbedModule(clusters = 1),
        seed = 5L,
        spaces = Seq(SpaceId(0), SpaceId(1)),
        settings = SaveScenarios.settings
      ),
      settings = TickLoop.Settings(tickDuration = 1.second, latency = 0L, maxCatchUp = 2),
      clock = () => {
        calls += 1L
        calls
      },
      listeners = Seq(new LoopListener {
        override def submitted(inputs: Seq[InputAction], results: Seq[InputResult]): Unit = ()

        override def stepped(simulation: Simulation): Unit = ()

        override def measured(metrics: TickMetrics): Unit = collected += metrics
      })
    )

    loop.submit(setTax(SpaceId(1)))
    loop.runOnce()
    loop.step(2)
    loop.runOnce()

    collected.map(metrics => (metrics.tick, metrics.inputs, metrics.inputsNanos, metrics.stepNanos)).toList shouldBe List(
      (Tick(0L), 1, 1L, 53L),
      (Tick(1L), 0, 0L, 53L)
    )
    collected.foreach { metrics =>
      metrics.stages.map(stage => (stage.space, stage.stage, stage.nanos)) shouldBe
        (for {
          space <- Vector(SpaceId(0), SpaceId(1))
          stage <- TickStage.values.toVector
        } yield (space, stage, 1L))
    }
    collected(1).stages.filter(_.stage == TickStage.Activation).map(_.count).sum should be > 0
  }

  it should "record ticks and stages as flight recorder events" in {
    val recording = Recording()
    val file = Files.createTempFile("owe-", ".jfr")
    try {
      recording.enable("owe.Tick")
      recording.enable("owe.Stage")
      recording.start()
      val loop = TickLoop(
        initial = Simulation.create(
          module = TestbedModule(clusters = 1),
          seed = 5L,
          spaces = Seq(SpaceId(0)),
          settings = SaveScenarios.settings
        ),
        settings = TickLoop.Settings(tickDuration = 1.second, latency = 0L, maxCatchUp = 2)
      )
      loop.submit(setTax(SpaceId(0)))
      loop.runOnce()
      loop.step(2)
      loop.runOnce()
      recording.stop()
      recording.dump(file)

      val thread = Thread.currentThread().getName
      val events = RecordingFile.readAllEvents(file).asScala.toVector.filter(_.getThread.getJavaName == thread)
      val ticks = events.filter(_.getEventType.getName == "owe.Tick")
      val stages = events.filter(_.getEventType.getName == "owe.Stage")

      ticks.map(event => (event.getLong("tick"), event.getInt("inputs"))).sorted shouldBe Vector((0L, 1), (1L, 0))
      stages.map(event => (event.getLong("tick"), event.getString("stage"))).sorted shouldBe
        (for {
          tick <- Vector(0L, 1L)
          stage <- TickStage.values.toVector
        } yield (tick, stage.toString)).sorted
      stages.map(_.getInt("space")).distinct shouldBe Vector(0)
    } finally {
      recording.close()
      Files.deleteIfExists(file): Unit
    }
  }

  "A SystemLoggerSink" should "write to the platform logger with the simulation context" in {
    val name = "owe.simulation.test"
    val logger = Logger.getLogger(name)
    val records = mutable.ListBuffer.empty[LogRecord]
    val handler = new Handler {
      override def publish(record: LogRecord): Unit = records += record
      override def flush(): Unit = ()
      override def close(): Unit = ()
    }
    logger.setUseParentHandlers(false)
    logger.addHandler(handler)
    try {
      val sink = SystemLoggerSink(System.getLogger(name))
      logger.setLevel(Level.INFO)
      LogLevel.values.map(sink.enabled).toList shouldBe List(false, false, true, true, true)

      logger.setLevel(Level.ALL)
      LogLevel.values.foreach(level =>
        sink.write(
          level = level,
          tick = Tick(3L),
          space = SpaceId(1),
          entity = EntityId(index = 2, generation = 0),
          message = s"$level"
        )
      )
      sink.write(level = LogLevel.Info, tick = Tick(4L), space = SpaceId(0), entity = EntityId.Empty, message = "system")

      records.map(record => (record.getLevel, record.getMessage)).toList shouldBe List(
        (Level.FINER, "tick=3 space=1 entity=2 Trace"),
        (Level.FINE, "tick=3 space=1 entity=2 Debug"),
        (Level.INFO, "tick=3 space=1 entity=2 Info"),
        (Level.WARNING, "tick=3 space=1 entity=2 Warning"),
        (Level.SEVERE, "tick=3 space=1 entity=2 Error"),
        (Level.INFO, "tick=4 space=0 entity=- system")
      )
      SystemLoggerSink().enabled(LogLevel.Error) shouldBe true
    } finally logger.removeHandler(handler)
  }

  private def setTax(space: SpaceId): InputAction =
    TestbedActions.setTax(tick = Tick(0L), player = PlayerId(0), sequence = 1L, space = space, percent = 10)
}
