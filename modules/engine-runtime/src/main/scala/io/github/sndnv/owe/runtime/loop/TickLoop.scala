package io.github.sndnv.owe.runtime.loop

import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.input.InputAction
import io.github.sndnv.owe.runtime.observability.MetricsObserver
import io.github.sndnv.owe.runtime.verification.HeavyMode
import io.github.sndnv.owe.simulation.Simulation

import java.util.concurrent.ConcurrentLinkedQueue
import java.util.concurrent.locks.LockSupport
import scala.collection.mutable
import scala.concurrent.duration.Duration
import scala.concurrent.duration.FiniteDuration

final class TickLoop(
  initial: Simulation,
  settings: TickLoop.Settings,
  clock: () => Long = () => System.nanoTime(),
  listeners: Seq[LoopListener] = Seq.empty,
  heavy: Option[HeavyMode] = None
) {
  private val commands: ConcurrentLinkedQueue[TickLoop.Command] = ConcurrentLinkedQueue()
  private val pending: mutable.TreeMap[Long, mutable.ArrayBuffer[InputAction]] = mutable.TreeMap.empty
  private val observer: MetricsObserver = MetricsObserver(clock)
  private var simulation: Simulation = initial
  private var paused: Boolean = true
  private var stopped: Boolean = false
  private var speedPercent: Int = TickLoop.NormalSpeed
  private var deadline: Long = 0L
  private var pendingSteps: Long = 0L
  @volatile private var current: Long = initial.tick.value
  @volatile private var failed: Option[Throwable] = None
  @volatile private var thread: Option[Thread] = None

  def tick: Tick = Tick(current)

  def failure: Option[Throwable] = failed

  def submit(action: InputAction): Unit = enqueue(TickLoop.Command.Submit(action))

  def pause(): Unit = enqueue(TickLoop.Command.Pause)

  def resume(): Unit = enqueue(TickLoop.Command.Resume)

  def step(ticks: Int): Unit = {
    require(ticks > 0, s"Ticks to step must be positive but [$ticks] provided")
    enqueue(TickLoop.Command.Step(ticks))
  }

  def speed(percent: Int): Unit = {
    require(percent > 0, s"Speed must be positive but [$percent] provided")
    require(
      percent.toLong <= settings.tickDuration.toNanos * TickLoop.NormalSpeed,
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
    } catch { case error: Throwable => failed = Some(error) }

  private def handle(command: TickLoop.Command): Unit =
    command match {
      case TickLoop.Command.Submit(action) =>
        val stamp = if (paused) current + pendingSteps else current + settings.latency
        pending.getOrElseUpdate(stamp, mutable.ArrayBuffer.empty) += action.copy(tick = Tick(stamp)): Unit
      case TickLoop.Command.Pause =>
        paused = true
      case TickLoop.Command.Resume =>
        if (paused) {
          paused = false
          pendingSteps = 0L
          deadline = clock() + interval
        }
      case TickLoop.Command.Step(ticks) =>
        if (paused) pendingSteps += ticks
      case TickLoop.Command.Speed(percent) =>
        val last = deadline - interval
        speedPercent = percent
        if (!paused) deadline = last + interval
      case TickLoop.Command.Stop =>
        stopped = true
    }

  private def runTick(): Unit = {
    applyInputs()
    val metrics = observer.step(simulation)
    simulation = heavy.fold(simulation)(_.check(simulation))
    current = simulation.tick.value
    listeners.foreach(_.stepped(simulation))
    listeners.foreach(_.measured(metrics))
  }

  private def applyInputs(): Unit =
    pending.remove(current).foreach { batch =>
      val inputs = batch.toVector
      val start = clock()
      val results = simulation.submit(inputs)
      observer.applied(inputs.size, clock() - start)
      listeners.foreach(_.submitted(inputs, results))
    }

  private def interval: Long = settings.tickDuration.toNanos * TickLoop.NormalSpeed / speedPercent

  private def enqueue(command: TickLoop.Command): Unit = {
    commands.add(command): Unit
    thread.foreach(LockSupport.unpark)
  }
}

object TickLoop {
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

  private enum Command {
    case Submit(action: InputAction)
    case Pause
    case Resume
    case Step(ticks: Int)
    case Speed(percent: Int)
    case Stop
  }
}
