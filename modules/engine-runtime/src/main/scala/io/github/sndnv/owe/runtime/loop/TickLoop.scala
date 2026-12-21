package io.github.sndnv.owe.runtime.loop

import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.input.InputAction
import io.github.sndnv.owe.runtime.observability.MetricsObserver
import io.github.sndnv.owe.runtime.verification.Checksums
import io.github.sndnv.owe.runtime.verification.HeavyMode
import io.github.sndnv.owe.simulation.Simulation

import java.util.concurrent.ConcurrentLinkedQueue
import java.util.concurrent.locks.LockSupport
import scala.collection.immutable.SortedSet
import scala.collection.mutable
import scala.concurrent.duration.Duration
import scala.concurrent.duration.FiniteDuration

final class TickLoop(
  initial: Simulation,
  settings: TickLoop.Settings,
  clock: () => Long = () => System.nanoTime(),
  listeners: Seq[LoopListener] = Seq.empty,
  heavy: Option[HeavyMode] = None,
  checkpoints: Option[Checkpoints] = None
) {
  private val commands: ConcurrentLinkedQueue[TickLoop.Command] = ConcurrentLinkedQueue()
  private val pending: mutable.TreeMap[Long, mutable.ArrayBuffer[InputAction]] = mutable.TreeMap.empty
  private val observer: MetricsObserver = MetricsObserver(clock)
  private var simulation: Simulation = initial
  private var paused: Boolean = true
  private var stopped: Boolean = false
  private var early: Boolean = false
  private var speedPercent: Int = TickLoop.NormalSpeed
  private var deadline: Long = 0L
  private var pendingSteps: Long = 0L
  @volatile private var current: Long = initial.tick.value
  @volatile private var failed: Option[Throwable] = None
  @volatile private var thread: Option[Thread] = None
  private var reported: Option[(Boolean, Int, Vector[Tick])] = None

  private val access: TickLoop.Access = new TickLoop.Access {
    override def simulation: Simulation = TickLoop.this.simulation

    override def settings: TickLoop.Settings = TickLoop.this.settings

    override def state: TickLoop.State =
      TickLoop.State(
        tick = Tick(current),
        paused = paused,
        speed = speedPercent,
        checkpoints = checkpoints.fold(Vector.empty[Tick])(_.ticks)
      )

    override def checkpoint(): Either[LoopRejection, Tick] =
      checkpoints.toRight(LoopRejection.CheckpointsDisabled).flatMap { store =>
        if (early) Left(LoopRejection.InputsOutstanding)
        else {
          store.take(simulation)
          Right(Tick(current))
        }
      }

    override def replayFrom(tick: Tick): Either[LoopRejection, Tick] =
      checkpoints.toRight(LoopRejection.CheckpointsDisabled).flatMap { store =>
        if (tick.value > current) Left(LoopRejection.TickNotReached)
        else
          store.restore(tick).toRight(LoopRejection.NoCheckpoint).map { restored =>
            TickLoop.this.simulation = restored
            current = restored.tick.value
            paused = true
            early = false
            pendingSteps = 0L
            pending.clear()
            observer.reset()
            listeners.foreach(_.replayed(restored))
            restored.tick
          }
      }

    override def checksums(): Either[LoopRejection, Checksums] =
      Either.cond(!early, Checksums.of(simulation), LoopRejection.InputsOutstanding)

    override def submit(action: InputAction): Unit = handle(TickLoop.Command.Submit(action))

    override def pause(): Unit = handle(TickLoop.Command.Pause)

    override def resume(): Unit = handle(TickLoop.Command.Resume)

    override def step(ticks: Int): Either[LoopRejection, Unit] =
      Either.cond(ticks > 0 && ticks <= TickLoop.MaxSteps, handle(TickLoop.Command.Step(ticks)), LoopRejection.InvalidStep)

    override def speed(percent: Int): Either[LoopRejection, Unit] =
      Either.cond(
        percent > 0 && percent.toLong <= maxSpeed,
        handle(TickLoop.Command.Speed(percent)),
        LoopRejection.InvalidSpeed
      )
  }

  def tick: Tick = Tick(current)

  def failure: Option[Throwable] = failed

  private[runtime] def queued: Int = commands.size

  def execute(task: TickLoop.Access => Unit): Unit = enqueue(TickLoop.Command.Execute(task))

  def submit(action: InputAction): Unit = enqueue(TickLoop.Command.Submit(action))

  def pause(): Unit = enqueue(TickLoop.Command.Pause)

  def resume(): Unit = enqueue(TickLoop.Command.Resume)

  def step(ticks: Int): Unit = {
    require(
      ticks > 0 && ticks <= TickLoop.MaxSteps,
      s"Ticks to step must be within [1, ${TickLoop.MaxSteps}] but [$ticks] provided"
    )
    enqueue(TickLoop.Command.Step(ticks))
  }

  def speed(percent: Int): Unit = {
    require(percent > 0, s"Speed must be positive but [$percent] provided")
    require(
      percent.toLong <= maxSpeed,
      s"Speed [$percent] is too high for a tick duration of [${settings.tickDuration}]"
    )
    enqueue(TickLoop.Command.Speed(percent))
  }

  def stop(): Unit = enqueue(TickLoop.Command.Stop)

  def start(): Thread = {
    require(thread.isEmpty, "The loop has already been started")
    val started = Thread.ofPlatform().name("owe-simulation").unstarted(() => run())
    thread = Some(started)
    started.start()
    started
  }

  private[runtime] def runOnce(): Option[Long] = {
    Iterator.continually(commands.poll()).takeWhile(_ != null).foreach(handle)
    report()
    if (stopped) None
    else if (paused) {
      val ticks = Math.min(pendingSteps, settings.maxCatchUp.toLong)
      (0L until ticks).foreach(_ => runTick())
      pendingSteps -= ticks
      if (pendingSteps > 0L) Some(0L)
      else {
        applyInputs()
        None
      }
    } else {
      val now = clock()
      var ran = 0
      while (now - deadline >= 0L && ran < settings.maxCatchUp) {
        runTick()
        deadline += interval
        ran += 1
      }
      if (now - deadline >= 0L) deadline = now + interval
      Some(deadline - now)
    }
  }

  private def run(): Unit =
    try {
      var wait = runOnce()
      while (!stopped) {
        wait.fold(LockSupport.park())(LockSupport.parkNanos)
        if (Thread.interrupted()) stopped = true
        else wait = runOnce()
      }
    } catch {
      case error: Throwable =>
        failed = Some(error)
        commands.clear()
        listeners.foreach { listener =>
          try listener.failed(error)
          catch { case other: Throwable => if (other ne error) error.addSuppressed(other) }
        }
    }

  private def handle(command: TickLoop.Command): Unit =
    command match {
      case TickLoop.Command.Execute(task) =>
        if (!stopped) task(access)
      case TickLoop.Command.Submit(action) =>
        val stamp = if (paused) current + pendingSteps else current + settings.latency
        pending.getOrElseUpdate(stamp, mutable.ArrayBuffer.empty) += action.copy(tick = Tick(stamp)): Unit
      case TickLoop.Command.Pause =>
        paused = true
        pendingSteps = 0L
      case TickLoop.Command.Resume =>
        if (paused) {
          paused = false
          pendingSteps = 0L
          deadline = clock() + interval
        }
      case TickLoop.Command.Step(ticks) =>
        pendingSteps += ticks
      case TickLoop.Command.Speed(percent) =>
        val last = deadline - interval
        speedPercent = percent
        if (!paused) deadline = last + interval
      case TickLoop.Command.Stop =>
        stopped = true
    }

  private def runTick(): Unit = {
    applyInputs()
    val tick = Tick(current)
    observer.watch(watched())
    val metrics = observer.step(simulation)
    early = false
    trace(tick)
    simulation = heavy.fold(simulation)(_.check(simulation))
    current = simulation.tick.value
    listeners.foreach(_.stepped(simulation))
    listeners.foreach(_.measured(metrics))
  }

  private def applyInputs(): Unit =
    pending.remove(current).foreach { batch =>
      val inputs = batch.toVector
      observer.watch(watched())
      val start = clock()
      val results = simulation.submit(inputs, observer)
      observer.applied(inputs.size, clock() - start)
      checkpoints.foreach(_.record(tick = Tick(current), inputs = inputs))
      early = true
      trace(Tick(current))
      listeners.foreach(_.submitted(inputs, results))
    }

  private def watched(): SortedSet[EntityId] =
    listeners.foldLeft(SortedSet.empty[EntityId])(_ ++ _.watched)

  private def trace(tick: Tick): Unit = {
    val events = observer.traces()
    if (events.nonEmpty) listeners.foreach(_.traced(tick, events))
  }

  private def report(): Unit = {
    val state = access.state
    val changed = (state.paused, state.speed, state.checkpoints)
    if (!reported.contains(changed)) {
      reported = Some(changed)
      listeners.foreach(_.changed(state))
    }
  }

  private def interval: Long = settings.tickDuration.toNanos * TickLoop.NormalSpeed / speedPercent

  private def maxSpeed: Long = settings.tickDuration.toNanos * TickLoop.NormalSpeed

  private def enqueue(command: TickLoop.Command): Unit =
    if (failed.isEmpty) {
      commands.add(command): Unit
      thread.foreach(LockSupport.unpark)
    }
}

object TickLoop {
  val MaxSteps: Int = 10000

  private val NormalSpeed: Int = 100

  final case class Settings(tickDuration: FiniteDuration, latency: Long, maxCatchUp: Int) {
    require(tickDuration > Duration.Zero, s"Tick duration must be positive but [$tickDuration] provided")
    require(
      tickDuration.toNanos <= Long.MaxValue / NormalSpeed,
      s"Tick duration must be at most [${Long.MaxValue / NormalSpeed}] nanoseconds but [$tickDuration] provided"
    )
    require(
      latency >= 0L && latency <= Int.MaxValue,
      s"Input latency must be within [0, ${Int.MaxValue}] but [$latency] provided"
    )
    require(maxCatchUp > 0, s"Catch-up limit must be positive but [$maxCatchUp] provided")
  }

  final case class State(tick: Tick, paused: Boolean, speed: Int, checkpoints: Vector[Tick])

  trait Access {
    def simulation: Simulation

    def settings: Settings

    def state: State

    def checkpoint(): Either[LoopRejection, Tick]

    def replayFrom(tick: Tick): Either[LoopRejection, Tick]

    def checksums(): Either[LoopRejection, Checksums]

    def submit(action: InputAction): Unit

    def pause(): Unit

    def resume(): Unit

    def step(ticks: Int): Either[LoopRejection, Unit]

    def speed(percent: Int): Either[LoopRejection, Unit]
  }

  private enum Command {
    case Execute(task: Access => Unit)
    case Submit(action: InputAction)
    case Pause
    case Resume
    case Step(ticks: Int)
    case Speed(percent: Int)
    case Stop
  }
}
