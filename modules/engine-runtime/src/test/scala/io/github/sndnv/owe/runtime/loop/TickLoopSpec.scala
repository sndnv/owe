package io.github.sndnv.owe.runtime.loop

import io.github.sndnv.owe.api.core.SpaceId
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
import io.github.sndnv.owe.game.testbed.transit.TransitModule
import io.github.sndnv.owe.runtime.observability.TickMetrics
import io.github.sndnv.owe.runtime.replay.Goldens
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
import io.github.sndnv.owe.simulation.tick.TickObserver
import io.github.sndnv.owe.simulation.tick.TickStage
import io.github.sndnv.owe.simulation.tick.TraceEvent
import org.scalatest.Assertion
import org.scalatest.concurrent.Eventually
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.scalatest.time.Seconds
import org.scalatest.time.Span

import scala.collection.immutable.SortedMap
import scala.collection.immutable.SortedSet
import scala.collection.mutable
import scala.concurrent.duration.*

class TickLoopSpec extends AnyFlatSpec with Matchers with Eventually {
  import TickLoopSpec.Failing
  import TickLoopSpec.Faulty
  import TickLoopSpec.Fixture
  import TickLoopSpec.Transit
  import TickLoopSpec.Watcher
  import TickLoopSpec.testbedCheckpoints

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

  it should "run tasks between ticks in order with its other commands" in {
    val fixture = Fixture(TickLoop.Settings(tickDuration = 50.millis, latency = 0L, maxCatchUp = 10))
    val loop = fixture.loop
    val states = mutable.ListBuffer.empty[TickLoop.State]
    def observe(): Unit = loop.execute(access => states += access.state)

    observe()
    loop.speed(200)
    loop.resume()
    observe()
    loop.runOnce()
    fixture.at(25.millis)
    loop.runOnce()
    loop.pause()
    loop.execute(access => fixture.events += s"task ${access.simulation.tick.value}")
    observe()
    loop.runOnce()
    loop.stop()
    observe()
    loop.runOnce()

    states.toList shouldBe List(
      TickLoop.State(tick = Tick(0L), paused = true, speed = 100, checkpoints = Vector.empty),
      TickLoop.State(tick = Tick(0L), paused = false, speed = 200, checkpoints = Vector.empty),
      TickLoop.State(tick = Tick(1L), paused = true, speed = 200, checkpoints = Vector.empty)
    )
    fixture.events.toList shouldBe List("stepped 1", "task 1")
  }

  it should "replay from its checkpoints to the checksums of the continuous run" in {
    val transit = Transit(latency = 2L)
    val loop = transit.loop
    val outcomes = mutable.ListBuffer.empty[Either[LoopRejection, Tick]]
    def checkpoint(): Unit = loop.execute(access => outcomes += access.checkpoint())

    checkpoint()
    (0 until 40).foreach { tick =>
      transit.inputs(tick)
      loop.runOnce()
      loop.step(1)
      runUntilIdle(loop)
    }
    loop.resume()
    checkpoint()
    loop.runOnce()
    (40 until 80).foreach { tick =>
      transit.inputs(tick)
      transit.advance()
      loop.runOnce()
    }
    loop.pause()
    checkpoint()
    (80 until 120).foreach { tick =>
      transit.inputs(tick)
      loop.step(1)
      runUntilIdle(loop)
    }

    loop.tick shouldBe Tick(120L)
    outcomes.toList shouldBe List(Right(Tick(0L)), Right(Tick(40L)), Right(Tick(80L)))

    val ticks = (120 to 0 by -1).map(_.toLong)
    val replayed = ticks.map { tick =>
      var observed: Option[(Either[LoopRejection, Tick], Checksums, TickLoop.State)] = None
      loop.execute { access =>
        observed = Some((access.replayFrom(Tick(tick)), Checksums.of(access.simulation), access.state))
      }
      loop.runOnce()
      observed
    }

    replayed shouldBe ticks.map { tick =>
      Some(
        (
          Right(Tick(tick)),
          transit.checksums(tick),
          TickLoop.State(
            tick = Tick(tick),
            paused = true,
            speed = 100,
            checkpoints = Vector(0L, 40L, 80L).filter(_ <= tick).map(Tick(_))
          )
        )
      )
    }
    transit.replays.toList shouldBe ticks.toList
  }

  it should "reject checkpoints and checksums while inputs given during a pause are outstanding" in {
    val checkpoints = testbedCheckpoints()
    val fixture =
      Fixture(TickLoop.Settings(tickDuration = 50.millis, latency = 0L, maxCatchUp = 10), checkpoints = Some(checkpoints))
    val loop = fixture.loop
    val outcomes = mutable.ListBuffer.empty[Either[LoopRejection, Tick]]
    val checksums = mutable.ListBuffer.empty[Either[LoopRejection, Checksums]]
    def checkpoint(): Unit =
      loop.execute { access =>
        outcomes += access.checkpoint()
        checksums += access.checksums()
      }

    loop.submit(setTax(sequence = 1L, percent = 10))
    loop.runOnce()
    checkpoints.recordedBatches shouldBe 0
    checkpoint()
    loop.runOnce()
    loop.step(1)
    runUntilIdle(loop)
    checkpoint()
    loop.submit(setTax(sequence = 2L, percent = 20))
    loop.runOnce()
    checkpoint()
    loop.runOnce()

    outcomes.toList shouldBe List(Left(LoopRejection.InputsOutstanding), Right(Tick(1L)), Left(LoopRejection.InputsOutstanding))
    checksums.toList.map(_.map(_.tick)) shouldBe List(
      Left(LoopRejection.InputsOutstanding),
      Right(Tick(1L)),
      Left(LoopRejection.InputsOutstanding)
    )
    checkpoints.recordedBatches shouldBe 1
  }

  it should "reject checkpoints and replays it cannot serve" in {
    val outcomes = mutable.ListBuffer.empty[Either[LoopRejection, Tick]]
    val disabled = Fixture(TickLoop.Settings(tickDuration = 50.millis, latency = 0L, maxCatchUp = 10)).loop
    val enabled = Fixture(
      TickLoop.Settings(tickDuration = 50.millis, latency = 0L, maxCatchUp = 10),
      checkpoints = Some(testbedCheckpoints())
    ).loop
    var state: Option[TickLoop.State] = None

    disabled.execute { access =>
      outcomes += access.checkpoint()
      outcomes += access.replayFrom(Tick(0L))
    }
    disabled.runOnce()
    enabled.step(3)
    runUntilIdle(enabled)
    enabled.execute { access =>
      outcomes += access.replayFrom(Tick(2L))
      outcomes += access.checkpoint()
      outcomes += access.replayFrom(Tick(4L))
      outcomes += access.replayFrom(Tick(2L))
      outcomes += access.replayFrom(Tick(3L))
      state = Some(access.state)
    }
    enabled.runOnce()

    outcomes.toList shouldBe List(
      Left(LoopRejection.CheckpointsDisabled),
      Left(LoopRejection.CheckpointsDisabled),
      Left(LoopRejection.NoCheckpoint),
      Right(Tick(3L)),
      Left(LoopRejection.TickNotReached),
      Left(LoopRejection.NoCheckpoint),
      Right(Tick(3L))
    )
    state shouldBe Some(TickLoop.State(tick = Tick(3L), paused = true, speed = 100, checkpoints = Vector(Tick(3L))))
  }

  it should "drop the abandoned branch when it replays" in {
    val fixture = Fixture(
      TickLoop.Settings(tickDuration = 50.millis, latency = 2L, maxCatchUp = 10),
      checkpoints = Some(testbedCheckpoints())
    )
    val loop = fixture.loop
    val outcomes = mutable.ListBuffer.empty[Either[LoopRejection, Tick]]
    val checksums = mutable.ListBuffer.empty[Checksums]
    def control(task: TickLoop.Access => Either[LoopRejection, Tick]): Unit = loop.execute(access => outcomes += task(access))
    def measure(): Unit = loop.execute(access => checksums += Checksums.of(access.simulation))

    control(_.checkpoint())
    loop.step(3)
    runUntilIdle(loop)
    loop.submit(setTax(sequence = 1L, percent = 10))
    loop.runOnce()
    loop.step(2)
    runUntilIdle(loop)
    measure()
    loop.submit(setTax(sequence = 2L, percent = 20))
    loop.runOnce()
    loop.step(4)
    control(_.replayFrom(Tick(3L)))
    control(_.checkpoint())
    loop.runOnce() shouldBe None
    loop.tick shouldBe Tick(3L)

    loop.resume()
    loop.submit(setTax(sequence = 3L, percent = 30))
    control(_.replayFrom(Tick(3L)))
    fixture.at(1.second)
    loop.runOnce() shouldBe None
    loop.tick shouldBe Tick(3L)
    loop.step(2)
    runUntilIdle(loop)
    measure()
    control(_.replayFrom(Tick(5L)))
    measure()
    loop.runOnce()

    outcomes.toList shouldBe List(Right(Tick(0L)), Right(Tick(3L)), Right(Tick(3L)), Right(Tick(3L)), Right(Tick(5L)))
    checksums(1) shouldBe checksums(2)
    checksums(0) should not be checksums(1)
    fixture.events.filter(event => event.startsWith("inputs") || event.startsWith("replayed")).toList shouldBe List(
      "inputs 3: Accepted",
      "inputs 5: Accepted",
      "replayed 3",
      "replayed 3",
      "replayed 5"
    )
  }

  it should "not measure the inputs of an abandoned branch" in {
    val counts = mutable.ListBuffer.empty[(Long, Int)]
    val listener = new LoopListener {
      override def submitted(inputs: Seq[InputAction], results: Seq[InputResult]): Unit = ()

      override def stepped(simulation: Simulation): Unit = ()

      override def measured(metrics: TickMetrics): Unit = counts += metrics.tick.value -> metrics.inputs
    }
    val loop = TickLoop(
      initial = Simulation.create(
        module = TestbedModule(clusters = 1),
        seed = 5L,
        spaces = Seq(SaveScenarios.space),
        settings = SaveScenarios.settings
      ),
      settings = TickLoop.Settings(tickDuration = 50.millis, latency = 0L, maxCatchUp = 10),
      clock = () => 0L,
      listeners = Seq(listener),
      checkpoints = Some(testbedCheckpoints())
    )

    loop.execute(_.checkpoint(): Unit)
    loop.step(2)
    runUntilIdle(loop)
    loop.submit(setTax(sequence = 1L, percent = 10))
    loop.runOnce()
    loop.execute(_.replayFrom(Tick(0L)): Unit)
    loop.step(1)
    runUntilIdle(loop)

    counts.toList shouldBe List(0L -> 0, 1L -> 0, 0L -> 0)
  }

  it should "apply the commands given through its tasks like queued commands" in {
    val fixture = Fixture(TickLoop.Settings(tickDuration = 50.millis, latency = 2L, maxCatchUp = 10))
    val fastest = Fixture(TickLoop.Settings(tickDuration = 1.nano, latency = 0L, maxCatchUp = 1))
    val loop = fixture.loop
    val outcomes = mutable.ListBuffer.empty[Either[LoopRejection, Unit]]
    val states = mutable.ListBuffer.empty[TickLoop.State]
    def observe(): Unit = loop.execute(access => states += access.state)

    fastest.loop.execute { access =>
      outcomes += access.speed(100)
      outcomes += access.speed(101)
    }
    fastest.loop.runOnce()
    loop.execute { access =>
      outcomes += access.step(0)
      outcomes += access.speed(0)
      access.submit(setTax(sequence = 1L, percent = 10))
      outcomes += access.step(2)
      outcomes += access.speed(200)
    }
    observe()
    runUntilIdle(loop)
    loop.execute { access =>
      access.resume()
      access.submit(setTax(sequence = 2L, percent = 20))
    }
    loop.runOnce()
    fixture.at(100.millis)
    loop.runOnce()
    loop.execute(_.pause())
    observe()
    loop.runOnce()

    outcomes.toList shouldBe List(
      Right(()),
      Left(LoopRejection.InvalidSpeed),
      Left(LoopRejection.InvalidStep),
      Left(LoopRejection.InvalidSpeed),
      Right(()),
      Right(())
    )
    states.toList shouldBe List(
      TickLoop.State(tick = Tick(0L), paused = true, speed = 200, checkpoints = Vector.empty),
      TickLoop.State(tick = Tick(6L), paused = true, speed = 200, checkpoints = Vector.empty)
    )
    fixture.events.toList shouldBe List(
      "inputs 0: Accepted",
      "stepped 1",
      "stepped 2",
      "stepped 3",
      "stepped 4",
      "inputs 4: Accepted",
      "stepped 5",
      "stepped 6"
    )
  }

  it should "trace the entities its listeners watch while applying inputs and running ticks" in {
    def watching(indices: Range): SortedSet[EntityId] =
      indices.map(index => EntityId(index = index, generation = 0)).to(SortedSet)
    val first = Watcher(watching(0 until 1000 by 2))
    val second = Watcher(watching(1 until 1000 by 2))
    val idle = Watcher(SortedSet.empty)
    val traced = Transit(latency = 0L, watchers = Seq(first, second))
    val plain = Transit(latency = 0L, watchers = Seq(idle))
    val direct = Transit(latency = 0L)
    val expected = mutable.ListBuffer.empty[(Long, TraceEvent)]
    val observer = new TickObserver {
      override def started(space: SpaceId, stage: TickStage): Unit = ()

      override def finished(space: SpaceId, stage: TickStage, count: Int): Unit = ()

      override def traced: SortedSet[EntityId] = first.watched ++ second.watched

      override def trace(tick: Tick, event: TraceEvent): Unit = expected += tick.value -> event
    }

    (0 until 60).foreach { tick =>
      Seq(traced, plain).foreach { transit =>
        transit.inputs(tick)
        transit.loop.step(1)
        transit.loop.runOnce(): Unit
      }
      val inputs = Goldens.transitScript(module = direct.module, tick = tick)
      if (inputs.nonEmpty) direct.initial.submit(inputs, observer): Unit
      direct.initial.step(observer)
    }

    val received = first.received.toList.flatMap((tick, events) => events.map(tick.value -> _))
    received shouldBe expected.toList
    second.received shouldBe first.received
    received.map(_._2.kind).toSet.size should be > 3
    received.map(_._2.entity).toSet.exists(second.watched.contains) shouldBe true
    idle.received shouldBe empty
    traced.checksums shouldBe plain.checksums
  }

  it should "report changes of its state but not of its tick to its listeners" in {
    val changes = mutable.ListBuffer.empty[TickLoop.State]
    val listener = new LoopListener {
      override def submitted(inputs: Seq[InputAction], results: Seq[InputResult]): Unit = ()

      override def stepped(simulation: Simulation): Unit = ()

      override def changed(state: TickLoop.State): Unit = changes += state
    }
    val settings = TickLoop.Settings(tickDuration = 50.millis, latency = 0L, maxCatchUp = 10)
    val loop = TickLoop(
      initial = Simulation.create(
        module = TestbedModule(clusters = 1),
        seed = 5L,
        spaces = Seq(SaveScenarios.space),
        settings = SaveScenarios.settings
      ),
      settings = settings,
      clock = () => 0L,
      listeners = Seq(listener),
      checkpoints = Some(testbedCheckpoints())
    )
    var exposed: Option[TickLoop.Settings] = None

    loop.runOnce()
    loop.step(2)
    runUntilIdle(loop)
    loop.speed(200)
    loop.runOnce()
    loop.execute { access =>
      access.checkpoint(): Unit
      exposed = Some(access.settings)
    }
    loop.runOnce()
    loop.resume()
    loop.runOnce()
    loop.resume()
    loop.runOnce()
    loop.pause()
    loop.execute(_.replayFrom(Tick(2L)): Unit)
    loop.runOnce()

    changes.toList shouldBe List(
      TickLoop.State(tick = Tick(0L), paused = true, speed = 100, checkpoints = Vector.empty),
      TickLoop.State(tick = Tick(2L), paused = true, speed = 200, checkpoints = Vector.empty),
      TickLoop.State(tick = Tick(2L), paused = true, speed = 200, checkpoints = Vector(Tick(2L))),
      TickLoop.State(tick = Tick(2L), paused = false, speed = 200, checkpoints = Vector(Tick(2L))),
      TickLoop.State(tick = Tick(2L), paused = true, speed = 200, checkpoints = Vector(Tick(2L)))
    )
    exposed shouldBe Some(settings)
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
    loop.execute(access => fixture.events += s"task ${access.simulation.tick.value} on ${Thread.currentThread().getName}")
    loop.stop()
    thread.join(10000L)

    thread.isAlive shouldBe false
    loop.tick shouldBe Tick(5L)
    loop.failure shouldBe None
    fixture.events.headOption shouldBe Some("inputs 0: Accepted")
    fixture.events.lastOption shouldBe Some("task 5 on owe-simulation")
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

  it should "report failed ticks and tasks to its listeners" in {
    val reported = mutable.ListBuffer.empty[String]
    val other = IllegalStateException("listener")
    val listeners = Seq(Failing(_ => throw other), Failing(error => throw error), Failing(error => reported += error.getMessage))
    val failing = TickLoop(
      initial =
        Simulation.create(module = Faulty(), seed = 1L, spaces = Seq(SaveScenarios.space), settings = SaveScenarios.settings),
      settings = TickLoop.Settings(tickDuration = 1.second, latency = 0L, maxCatchUp = 1),
      listeners = listeners
    )
    val tasked = TickLoop(
      initial = Simulation.create(
        module = TestbedModule(clusters = 1),
        seed = 5L,
        spaces = Seq(SaveScenarios.space),
        settings = SaveScenarios.settings
      ),
      settings = TickLoop.Settings(tickDuration = 1.second, latency = 0L, maxCatchUp = 1),
      listeners = listeners
    )

    val failingThread = failing.start()
    failing.step(1)
    failingThread.join(10000L)
    val taskedThread = tasked.start()
    tasked.execute(_ => throw IllegalStateException("task"))
    taskedThread.join(10000L)

    failingThread.isAlive shouldBe false
    taskedThread.isAlive shouldBe false
    reported.toList shouldBe List("faulty", "task")
    failing.failure.map(_.getSuppressed.toList) shouldBe Some(List(other))
    tasked.failure.map(_.getMessage) shouldBe Some("task")
  }

  it should "drop queued and new commands once it has failed" in {
    val ran = mutable.ListBuffer.empty[String]
    val loop = TickLoop(
      initial = Simulation.create(
        module = TestbedModule(clusters = 1),
        seed = 5L,
        spaces = Seq(SaveScenarios.space),
        settings = SaveScenarios.settings
      ),
      settings = TickLoop.Settings(tickDuration = 1.second, latency = 0L, maxCatchUp = 1)
    )

    val thread = loop.start()
    loop.execute { _ =>
      loop.execute(_ => ran += "queued": Unit)
      loop.submit(setTax(sequence = 1L, percent = 10))
      throw IllegalStateException("task")
    }
    thread.join(10000L)
    val queuedAtFailure = loop.queued
    loop.execute(_ => ran += "late": Unit)
    loop.submit(setTax(sequence = 2L, percent = 20))
    loop.step(1)
    loop.speed(50)
    loop.pause()
    loop.resume()
    loop.stop()

    loop.failure.map(_.getMessage) shouldBe Some("task")
    queuedAtFailure shouldBe 0
    loop.queued shouldBe 0
    ran shouldBe empty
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

  it should "cancel pending steps when paused and limit the steps of one request" in {
    val loop = Fixture(TickLoop.Settings(tickDuration = 1.second, latency = 0L, maxCatchUp = 2)).loop
    val results = mutable.ListBuffer.empty[Either[LoopRejection, Unit]]

    loop.step(5)
    loop.runOnce(): Unit
    val stepped = loop.tick
    loop.pause()
    runUntilIdle(loop)
    loop.execute { access =>
      results += access.step(TickLoop.MaxSteps + 1)
      results += access.step(TickLoop.MaxSteps)
      access.pause()
    }
    runUntilIdle(loop)

    stepped shouldBe Tick(2L)
    loop.tick shouldBe Tick(2L)
    results.toList shouldBe List(Left(LoopRejection.InvalidStep), Right(()))
  }

  it should "reject invalid settings and commands" in {
    val loop = Fixture(TickLoop.Settings(tickDuration = 1.second, latency = 0L, maxCatchUp = 1)).loop

    an[IllegalArgumentException] should be thrownBy TickLoop.Settings(tickDuration = Duration.Zero, latency = 0L, maxCatchUp = 1)
    an[IllegalArgumentException] should be thrownBy TickLoop.Settings(tickDuration = 1.second, latency = -1L, maxCatchUp = 1)
    an[IllegalArgumentException] should be thrownBy TickLoop.Settings(tickDuration = 1.second, latency = 0L, maxCatchUp = 0)
    an[IllegalArgumentException] should be thrownBy loop.step(0)
    an[IllegalArgumentException] should be thrownBy loop.step(TickLoop.MaxSteps + 1)
    noException should be thrownBy loop.step(TickLoop.MaxSteps)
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
  final class Fixture(
    settings: TickLoop.Settings,
    heavy: Option[HeavyMode] = None,
    clock: () => Long = () => 0L,
    checkpoints: Option[Checkpoints] = None
  ) {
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

      override def replayed(current: Simulation): Unit = events += s"replayed ${current.tick.value}"
    }

    val loop: TickLoop = TickLoop(
      initial = simulation,
      settings = settings,
      clock = () => now.getOrElse(clock()),
      listeners = Seq(listener, recorder),
      heavy = heavy,
      checkpoints = checkpoints
    )

    def at(time: FiniteDuration): Unit = now = Some(time.toNanos)
  }

  final class Watcher(entities: SortedSet[EntityId]) extends LoopListener {
    val received: mutable.ListBuffer[(Tick, Vector[TraceEvent])] = mutable.ListBuffer.empty

    override def submitted(inputs: Seq[InputAction], results: Seq[InputResult]): Unit = ()

    override def stepped(simulation: Simulation): Unit = ()

    override def watched: SortedSet[EntityId] = entities

    override def traced(tick: Tick, events: Vector[TraceEvent]): Unit = received += tick -> events
  }

  final class Transit(latency: Long, watchers: Seq[LoopListener] = Seq.empty) {
    private var now: Long = 0L
    private val interval: FiniteDuration = 50.millis

    val module: TransitModule = Goldens.transit.module()
    val initial: Simulation = Simulation.create(
      module = module,
      seed = 41L,
      spaces = Seq(Goldens.transitSpace),
      settings = Goldens.settings,
      maps = SortedMap(Goldens.transitSpace -> Goldens.transitMap)
    )
    val checksums: mutable.TreeMap[Long, Checksums] = mutable.TreeMap(initial.tick.value -> Checksums.of(initial))
    val replays: mutable.ListBuffer[Long] = mutable.ListBuffer.empty

    private val listener = new LoopListener {
      override def submitted(inputs: Seq[InputAction], results: Seq[InputResult]): Unit = ()

      override def stepped(simulation: Simulation): Unit = checksums.update(simulation.tick.value, Checksums.of(simulation))

      override def replayed(simulation: Simulation): Unit = replays += simulation.tick.value
    }

    val loop: TickLoop = TickLoop(
      initial = initial,
      settings = TickLoop.Settings(tickDuration = interval, latency = latency, maxCatchUp = 1),
      clock = () => now,
      listeners = listener +: watchers,
      checkpoints = Some(
        Checkpoints(format = Goldens.transit.format, module = () => Goldens.transit.module(), settings = Goldens.settings)
      )
    )

    def inputs(tick: Int): Unit = Goldens.transitScript(module = module, tick = tick).foreach(loop.submit)

    def advance(): Unit = now += interval.toNanos
  }

  final class Failing(react: Throwable => Unit) extends LoopListener {
    override def submitted(inputs: Seq[InputAction], results: Seq[InputResult]): Unit = ()

    override def stepped(simulation: Simulation): Unit = ()

    override def failed(error: Throwable): Unit = react(error)
  }

  def testbedCheckpoints(): Checkpoints =
    Checkpoints(format = SaveFormat.Current, module = () => TestbedModule(clusters = 1), settings = SaveScenarios.settings)

  final class Faulty extends Crates.Module(schema = 1, behavior = 1, steps = Seq.empty) {
    object Broken extends Crates.Idle(typeName = "faulty.broken") {
      override def update(context: EntityContext.Update): WakeRequest = throw IllegalStateException("faulty")
    }

    override val entityTypes: Seq[EntityType] = Seq(Broken)

    override def initialize(context: SystemView.Setup): Unit =
      context.spawn(Broken, WakeRequest.at(Tick(0L)))(_ => ()): Unit
  }
}
