package io.github.sndnv.owe.runtime.loop

import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.entity.EntityContext
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.entity.EntityType
import io.github.sndnv.owe.api.entity.WakeRequest
import io.github.sndnv.owe.api.input.InputAction
import io.github.sndnv.owe.api.input.InputResult
import io.github.sndnv.owe.api.input.PlayerId
import io.github.sndnv.owe.api.system.SystemView
import io.github.sndnv.owe.game.testbed.TestbedActions
import io.github.sndnv.owe.game.testbed.TestbedModule
import io.github.sndnv.owe.runtime.replay.ReplayRecorder
import io.github.sndnv.owe.runtime.replay.ReplayRunner
import io.github.sndnv.owe.runtime.save.Crates
import io.github.sndnv.owe.runtime.save.SaveFormat
import io.github.sndnv.owe.runtime.save.SaveScenarios
import io.github.sndnv.owe.runtime.verification.Checksums
import io.github.sndnv.owe.runtime.verification.Divergence
import io.github.sndnv.owe.runtime.verification.HeavyMode
import io.github.sndnv.owe.runtime.verification.Hidden
import io.github.sndnv.owe.simulation.Simulation
import org.scalatest.Assertion
import org.scalatest.concurrent.Eventually
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.scalatest.time.Seconds
import org.scalatest.time.Span

import scala.collection.mutable
import scala.concurrent.duration.*

class TickLoopSpec extends AnyFlatSpec with Matchers with Eventually {
  import TickLoopSpec.Faulty
  import TickLoopSpec.Fixture

  "A TickLoop" should "run ticks at a fixed timestep and speed" in {
    val fixture = Fixture(TickLoop.Settings(tickDuration = 50.millis, latency = 0L, maxCatchUp = 10))
    val loop = fixture.loop

    loop.resume()
    loop.runOnce() shouldBe Some(nanos(50.millis))
    fixture.at(49.millis)
    loop.runOnce() shouldBe Some(nanos(1.milli))
    loop.tick shouldBe Tick(0L)
    fixture.at(50.millis)
    loop.runOnce() shouldBe Some(nanos(50.millis))
    loop.tick shouldBe Tick(1L)
    fixture.at(200.millis)
    loop.runOnce() shouldBe Some(nanos(50.millis))
    loop.tick shouldBe Tick(4L)

    loop.speed(200)
    loop.runOnce() shouldBe Some(nanos(25.millis))
    fixture.at(225.millis)
    loop.runOnce() shouldBe Some(nanos(25.millis))
    loop.tick shouldBe Tick(5L)

    loop.speed(50)
    loop.runOnce() shouldBe Some(nanos(100.millis))
    fixture.at(325.millis)
    loop.runOnce() shouldBe Some(nanos(100.millis))
    loop.tick shouldBe Tick(6L)
  }

  it should "keep the progress towards the next tick when the speed changes" in {
    val fixture = Fixture(TickLoop.Settings(tickDuration = 50.millis, latency = 0L, maxCatchUp = 10))
    val loop = fixture.loop

    loop.resume()
    loop.runOnce()
    fixture.at(40.millis)
    loop.speed(200)
    loop.runOnce() shouldBe Some(nanos(10.millis))
    loop.tick shouldBe Tick(1L)

    (60 to 240 by 20).foreach { time =>
      fixture.at(time.millis)
      loop.speed(150)
      loop.runOnce(): Unit
    }

    loop.tick shouldBe Tick(7L)
  }

  it should "limit how many ticks it catches up on" in {
    val fixture = Fixture(TickLoop.Settings(tickDuration = 50.millis, latency = 0L, maxCatchUp = 5))
    val loop = fixture.loop

    loop.resume()
    loop.runOnce() shouldBe Some(nanos(50.millis))
    fixture.at(1.second)
    loop.runOnce() shouldBe Some(nanos(50.millis))
    loop.tick shouldBe Tick(5L)
    loop.runOnce() shouldBe Some(nanos(50.millis))
    loop.tick shouldBe Tick(5L)
  }

  it should "drop the backlog when it reaches its catch-up limit exactly at the deadline" in {
    val fixture = Fixture(settings = TickLoop.Settings(tickDuration = 50.millis, latency = 0L, maxCatchUp = 2))
    val loop = fixture.loop

    loop.resume()
    loop.runOnce() shouldBe Some(nanos(50.millis))
    fixture.at(150.millis)
    loop.runOnce() shouldBe Some(nanos(50.millis))
    loop.tick shouldBe Tick(2L)
    loop.runOnce() shouldBe Some(nanos(50.millis))
    loop.tick shouldBe Tick(2L)
  }

  it should "keep its deadline when resumed while running" in {
    val fixture = Fixture(settings = TickLoop.Settings(tickDuration = 50.millis, latency = 0L, maxCatchUp = 10))
    val loop = fixture.loop

    loop.resume()
    loop.runOnce() shouldBe Some(nanos(50.millis))
    fixture.at(50.millis)
    loop.resume()
    loop.runOnce() shouldBe Some(nanos(50.millis))
    loop.tick shouldBe Tick(1L)
  }

  it should "pause, step, resume and stop" in {
    val fixture = Fixture(TickLoop.Settings(tickDuration = 50.millis, latency = 0L, maxCatchUp = 5))
    val loop = fixture.loop

    fixture.at(10.seconds)
    loop.runOnce() shouldBe None
    loop.tick shouldBe Tick(0L)

    loop.speed(400)
    loop.step(3)
    loop.runOnce() shouldBe None
    loop.tick shouldBe Tick(3L)

    loop.resume()
    loop.runOnce() shouldBe Some(nanos(12500.micros))
    loop.tick shouldBe Tick(3L)

    loop.step(2)
    loop.resume()
    loop.runOnce() shouldBe Some(nanos(12500.micros))
    loop.tick shouldBe Tick(3L)

    loop.pause()
    fixture.at(20.seconds)
    loop.runOnce() shouldBe None
    loop.tick shouldBe Tick(3L)

    loop.stop()
    loop.runOnce() shouldBe None
  }

  it should "run steps in passes of at most its catch-up limit" in {
    val fixture = Fixture(TickLoop.Settings(tickDuration = 50.millis, latency = 0L, maxCatchUp = 3))
    val loop = fixture.loop

    loop.step(10)
    loop.runOnce() shouldBe Some(0L)
    loop.tick shouldBe Tick(3L)

    loop.step(2)
    loop.runOnce() shouldBe Some(0L)
    loop.tick shouldBe Tick(6L)

    loop.resume()
    loop.runOnce() shouldBe Some(nanos(50.millis))
    loop.pause()
    loop.runOnce() shouldBe None
    loop.tick shouldBe Tick(6L)

    loop.step(4)
    loop.stop()
    loop.runOnce() shouldBe None
    loop.tick shouldBe Tick(6L)
  }

  it should "apply inputs submitted after a step once the steps have run" in {
    val fixture = Fixture(TickLoop.Settings(tickDuration = 50.millis, latency = 0L, maxCatchUp = 1))
    val loop = fixture.loop

    loop.step(2)
    loop.submit(setTax(sequence = 1L, percent = 10))
    runUntilIdle(loop)

    fixture.events.toList shouldBe List("stepped 1", "stepped 2", "inputs 2: Accepted")
  }

  it should "ignore commands that arrive after it stopped" in {
    val fixture = Fixture(TickLoop.Settings(tickDuration = 50.millis, latency = 0L, maxCatchUp = 5))
    val loop = fixture.loop

    loop.stop()
    loop.step(3)
    loop.runOnce() shouldBe None
    loop.tick shouldBe Tick(0L)
  }

  it should "stamp inputs with the latency while running and apply them at once while paused" in {
    val fixture = Fixture(TickLoop.Settings(tickDuration = 50.millis, latency = 2L, maxCatchUp = 10))
    val loop = fixture.loop

    loop.submit(setTax(sequence = 1L, percent = 10))
    loop.runOnce()
    loop.submit(setTax(sequence = 2L, percent = 20))
    loop.submit(setTax(sequence = 1L, percent = 30))
    loop.runOnce()

    fixture.events.toList shouldBe List("inputs 0: Accepted", "inputs 0: Rejected(DuplicateInput), Accepted")

    loop.resume()
    loop.submit(setTax(sequence = 3L, percent = 40))
    loop.runOnce()
    fixture.at(150.millis)
    loop.runOnce()

    fixture.events.drop(2).toList shouldBe List("stepped 1", "stepped 2", "inputs 2: Accepted", "stepped 3")
  }

  it should "record live runs that replay to the same checksums" in {
    val fixture = Fixture(
      TickLoop.Settings(tickDuration = 50.millis, latency = 2L, maxCatchUp = 3),
      heavy = Some(
        HeavyMode(
          format = SaveFormat.Current,
          module = () => TestbedModule(clusters = 1),
          settings = SaveScenarios.settings,
          interval = 5L
        )
      )
    )
    val loop = fixture.loop
    val farms = mutable.ListBuffer.empty[EntityId]
    fixture.simulation.inspect(SaveScenarios.space)(_.foreach(fixture.module.types.Farm)(farms += _))

    loop.submit(setTax(sequence = 1L, percent = 15))
    loop.runOnce()
    loop.step(4)
    runUntilIdle(loop)
    loop.resume()
    loop.submit(TestbedActions.found(tick = Tick(0L), player = player, sequence = 2L, space = SaveScenarios.space, homes = 4))
    loop.runOnce()
    fixture.at(500.millis)
    loop.runOnce()
    loop.speed(300)
    loop.submit(
      TestbedActions.boost(tick = Tick(0L), player = player, sequence = 3L, space = SaveScenarios.space, farm = farms.head)
    )
    loop.runOnce()
    fixture.at(700.millis)
    loop.runOnce()
    loop.pause()
    loop.submit(setTax(sequence = 4L, percent = 35))
    loop.submit(setTax(sequence = 4L, percent = 36))
    loop.runOnce()
    loop.step(10)
    runUntilIdle(loop)

    val replay = fixture.recorder.replay(fixture.last)

    loop.tick shouldBe Tick(20L)
    replay.batches.map(_.tick) shouldBe Seq(0L, 6L, 9L, 10L)
    ReplayRunner.run(
      replay = replay,
      format = SaveFormat.Current,
      module = () => TestbedModule(clusters = 1),
      settings = SaveScenarios.settings
    ) shouldBe None
  }

  it should "continue on the copies loaded by heavy mode" in {
    def run(heavy: Option[HeavyMode]): Simulation = {
      var last =
        Simulation.create(module = Hidden(), seed = 1L, spaces = Seq(SaveScenarios.space), settings = SaveScenarios.settings)
      val listener = new LoopListener {
        override def submitted(inputs: Seq[InputAction], results: Seq[InputResult]): Unit = ()

        override def stepped(simulation: Simulation): Unit = last = simulation
      }
      val loop = TickLoop(
        initial = last,
        settings = TickLoop.Settings(tickDuration = 50.millis, latency = 0L, maxCatchUp = 1),
        clock = () => 0L,
        listeners = Seq(listener),
        heavy = heavy
      )
      loop.step(20)
      runUntilIdle(loop)
      last
    }

    val heavy =
      HeavyMode(format = SaveFormat.Current, module = () => Hidden(), settings = SaveScenarios.settings, interval = 10L)

    Divergence.between(Checksums.of(run(None)), Checksums.of(run(Some(heavy)))) shouldBe
      Some(Divergence(Tick(20L), Vector("entity-type/hidden.counter")))
  }

  it should "wait for commands on its own thread while paused" in {
    val fixture =
      Fixture(TickLoop.Settings(tickDuration = 1.second, latency = 0L, maxCatchUp = 1), clock = () => System.nanoTime())
    val loop = fixture.loop

    val thread = loop.start()
    eventually(timeout(Span(10, Seconds)))(thread.getState shouldBe Thread.State.WAITING)
    loop.submit(setTax(sequence = 1L, percent = 10))
    loop.step(5)
    eventually(timeout(Span(10, Seconds)))(loop.tick shouldBe Tick(5L))
    loop.stop()
    thread.join(10000L)

    thread.isAlive shouldBe false
    loop.tick shouldBe Tick(5L)
    loop.failure shouldBe None
    fixture.events.headOption shouldBe Some("inputs 0: Accepted")
    an[IllegalArgumentException] should be thrownBy loop.start()
  }

  it should "run ticks in real time on its own thread" in {
    val loop = TickLoop(
      Simulation.create(
        module = TestbedModule(clusters = 1),
        seed = 5L,
        spaces = Seq(SaveScenarios.space),
        settings = SaveScenarios.settings
      ),
      TickLoop.Settings(tickDuration = 1.milli, latency = 0L, maxCatchUp = 1)
    )

    val thread = loop.start()
    loop.resume()
    eventually(timeout(Span(10, Seconds)))(loop.tick.value should be >= 3L)
    loop.stop()
    thread.join(10000L)

    thread.isAlive shouldBe false
    loop.failure shouldBe None
  }

  it should "stop its thread when the simulation fails" in {
    val loop = TickLoop(
      Simulation.create(module = Faulty(), seed = 1L, spaces = Seq(SaveScenarios.space), settings = SaveScenarios.settings),
      TickLoop.Settings(tickDuration = 1.second, latency = 0L, maxCatchUp = 1)
    )

    val thread = loop.start()
    loop.step(3)
    thread.join(10000L)

    thread.isAlive shouldBe false
    loop.failure.map(_.getMessage) shouldBe Some("faulty")
    loop.tick shouldBe Tick(0L)
  }

  it should "record fatal errors and stop its thread" in {
    val error = StackOverflowError("deep")
    val listener = new LoopListener {
      override def submitted(inputs: Seq[InputAction], results: Seq[InputResult]): Unit = ()

      override def stepped(simulation: Simulation): Unit = throw error
    }
    val loop = TickLoop(
      initial = Simulation.create(
        module = TestbedModule(clusters = 1),
        seed = 5L,
        spaces = Seq(SaveScenarios.space),
        settings = SaveScenarios.settings
      ),
      settings = TickLoop.Settings(tickDuration = 1.second, latency = 0L, maxCatchUp = 1),
      listeners = Seq(listener)
    )

    val thread = loop.start()
    loop.step(1)
    thread.join(10000L)

    thread.isAlive shouldBe false
    loop.failure shouldBe Some(error)
  }

  it should "stop its thread when the thread is interrupted" in {
    val loop = TickLoop(
      Simulation.create(
        module = TestbedModule(clusters = 1),
        seed = 5L,
        spaces = Seq(SaveScenarios.space),
        settings = SaveScenarios.settings
      ),
      TickLoop.Settings(tickDuration = 1.second, latency = 0L, maxCatchUp = 1)
    )

    val thread = loop.start()
    try {
      eventually(timeout(Span(10, Seconds)))(thread.getState shouldBe Thread.State.WAITING)
      thread.interrupt()
      thread.join(10000L)

      thread.isAlive shouldBe false
      loop.failure shouldBe None
    } finally loop.stop()
  }

  it should "reject invalid settings and commands" in {
    val loop = Fixture(TickLoop.Settings(tickDuration = 1.second, latency = 0L, maxCatchUp = 1)).loop

    an[IllegalArgumentException] should be thrownBy TickLoop.Settings(tickDuration = Duration.Zero, latency = 0L, maxCatchUp = 1)
    an[IllegalArgumentException] should be thrownBy TickLoop.Settings(tickDuration = 1.second, latency = -1L, maxCatchUp = 1)
    an[IllegalArgumentException] should be thrownBy TickLoop.Settings(tickDuration = 1.second, latency = 0L, maxCatchUp = 0)
    an[IllegalArgumentException] should be thrownBy loop.step(0)
    an[IllegalArgumentException] should be thrownBy loop.speed(0)

    an[IllegalArgumentException] should be thrownBy TickLoop.Settings(
      tickDuration = (Long.MaxValue / 100L + 1L).nanos,
      latency = 0L,
      maxCatchUp = 1
    )
    an[IllegalArgumentException] should be thrownBy TickLoop.Settings(
      tickDuration = 1.second,
      latency = Int.MaxValue.toLong + 1L,
      maxCatchUp = 1
    )
    noException should be thrownBy TickLoop.Settings(
      tickDuration = (Long.MaxValue / 100L).nanos,
      latency = Int.MaxValue.toLong,
      maxCatchUp = 1
    )

    val fastest = Fixture(TickLoop.Settings(tickDuration = 1.nano, latency = 0L, maxCatchUp = 1)).loop
    noException should be thrownBy fastest.speed(100)
    an[IllegalArgumentException] should be thrownBy fastest.speed(101)
  }

  private val player = PlayerId(0)

  private def setTax(sequence: Long, percent: Int): InputAction =
    TestbedActions.setTax(tick = Tick(0L), player = player, sequence = sequence, space = SaveScenarios.space, percent = percent)

  private def nanos(duration: FiniteDuration): Long = duration.toNanos

  private def runUntilIdle(loop: TickLoop): Assertion =
    (1 to 1000).find(_ => loop.runOnce().isEmpty) should not be empty
}

object TickLoopSpec {
  final class Fixture(settings: TickLoop.Settings, heavy: Option[HeavyMode] = None, clock: () => Long = () => 0L) {
    private var now: Option[Long] = None

    val events: mutable.ListBuffer[String] = mutable.ListBuffer.empty
    val module: TestbedModule = TestbedModule(clusters = 1)
    val simulation: Simulation =
      Simulation.create(module = module, seed = 5L, spaces = Seq(SaveScenarios.space), settings = SaveScenarios.settings)
    val recorder: ReplayRecorder = ReplayRecorder(format = SaveFormat.Current, simulation = simulation, interval = 1L)
    var last: Simulation = simulation

    private val listener = new LoopListener {
      override def submitted(inputs: Seq[InputAction], results: Seq[InputResult]): Unit =
        events += s"inputs ${inputs.head.tick.value}: ${results.map(_.outcome).mkString(", ")}"

      override def stepped(current: Simulation): Unit = {
        last = current
        events += s"stepped ${current.tick.value}"
      }
    }

    val loop: TickLoop = TickLoop(
      initial = simulation,
      settings = settings,
      clock = () => now.getOrElse(clock()),
      listeners = Seq(listener, recorder),
      heavy = heavy
    )

    def at(time: FiniteDuration): Unit = now = Some(time.toNanos)
  }

  final class Faulty extends Crates.Module(schema = 1, behavior = 1, steps = Seq.empty) {
    object Broken extends Crates.Idle(typeName = "faulty.broken") {
      override def update(context: EntityContext.Update): WakeRequest = throw IllegalStateException("faulty")
    }

    override val entityTypes: Seq[EntityType] = Seq(Broken)

    override def initialize(context: SystemView.Setup): Unit =
      context.spawn(Broken, WakeRequest.at(Tick(0L)))(_ => ()): Unit
  }
}
