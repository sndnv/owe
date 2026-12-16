package io.github.sndnv.owe.bench

import io.github.sndnv.owe.api.core.SpaceId
import io.github.sndnv.owe.api.entity.EntityType
import io.github.sndnv.owe.api.movement.MovementStatus
import io.github.sndnv.owe.simulation.Simulation
import io.github.sndnv.owe.simulation.tick.TickObserver
import io.github.sndnv.owe.simulation.tick.TickStage

import scala.collection.mutable

final class PathingLatency(walkers: Seq[EntityType]) extends TickObserver {
  private val waiting: mutable.TreeMap[Long, Long] = mutable.TreeMap.empty
  private val delays: mutable.TreeMap[Long, Long] = mutable.TreeMap.empty
  private var served: Long = 0L
  private var queued: Long = 0L
  private var longest: Int = 0
  private var ticks: Long = 0L
  private var last: Long = 0L
  private var initial: Int = 0

  override def started(space: SpaceId, stage: TickStage): Unit = ()

  override def finished(space: SpaceId, stage: TickStage, count: Int): Unit =
    if (stage == TickStage.Pathing) served += count.toLong

  def start(simulation: Simulation, space: SpaceId): Unit = {
    val tick = simulation.tick.value
    waitingIn(simulation = simulation, space = space).foreach(entity => waiting(entity) = tick)
    initial = waiting.size
  }

  def observe(simulation: Simulation, space: SpaceId): Unit = {
    val tick = simulation.tick.value
    val current = waitingIn(simulation = simulation, space = space)
    waiting.keys.toVector.filterNot(current.contains).foreach { entity =>
      record(tick - waiting(entity))
      waiting -= entity
    }
    current.foreach(entity => if (!waiting.contains(entity)) waiting(entity) = tick)
    queued += current.size.toLong
    longest = Math.max(longest, current.size)
    ticks += 1L
    last = tick
  }

  def report(): String = {
    val pending = waiting.values.toVector.map(since => last - since + 1L)
    val delayed = delays.values.sum
    val counts = (delays.toVector ++ pending.map(_ -> 1L) :+ (0L -> Math.max(0L, served - delayed)))
      .groupMapReduce(_._1)(_._2)(_ + _)
      .toVector
      .sorted
    val total = counts.map(_._2).sum
    def percentile(share: Double): Long = {
      val threshold = Math.ceil(share * total.toDouble).toLong
      counts.scanLeft((0L, 0L))((sum, entry) => (entry._1, sum._2 + entry._2)).find(_._2 >= threshold).fold(0L)(_._1)
    }
    val within = counts.filter(_._1 <= 10L).map(_._2).sum
    f"  pathing over [$ticks] ticks: [$served] requests served (${served.toDouble / ticks}%.1f per tick), " +
      f"queue mean ${queued.toDouble / ticks}%.1f / max $longest; latency p50 ${percentile(0.5)} / p99 ${percentile(0.99)} / " +
      f"max ${counts.lastOption.fold(0L)(_._1)} ticks, ${100.0 * within / Math.max(1L, total)}%.2f%% within 10 ticks; " +
      s"waiting at the start [$initial]; still waiting [${pending.size}] (oldest [${pending.maxOption.getOrElse(0L)}] ticks)"
  }

  private def waitingIn(simulation: Simulation, space: SpaceId): mutable.TreeSet[Long] = {
    val current = mutable.TreeSet.empty[Long]
    simulation.inspect(space) { view =>
      walkers.foreach(walker =>
        view.foreach(walker)(entity => if (view.statusOf(entity) == MovementStatus.Waiting) current += entity.value)
      )
    }
    current
  }

  private def record(delay: Long): Unit =
    delays(delay) = delays.getOrElse(delay, 0L) + 1L
}
