package io.github.sndnv.owe.runtime.session

import io.github.sndnv.owe.protocol.session.Perf
import io.github.sndnv.owe.protocol.session.StageTime
import io.github.sndnv.owe.runtime.observability.TickMetrics

import scala.collection.mutable

private[session] final class PerformanceTotals {
  private val stages: mutable.TreeMap[(Int, Int), StageTime] = mutable.TreeMap.empty
  private var tick: Long = 0L
  private var ticks: Int = 0
  private var inputNanos: Long = 0L
  private var stepNanos: Long = 0L
  private var sentAt: Long = 0L

  def add(metrics: TickMetrics): Unit = {
    tick = metrics.tick.value
    ticks += 1
    inputNanos += metrics.inputsNanos
    stepNanos += metrics.stepNanos
    metrics.stages.foreach { stage =>
      val key = (stage.space.value, stage.stage.ordinal)
      val total = stages.getOrElse(key, StageTime(space = stage.space.value, stage = stage.stage.toString))
      stages.update(
        key,
        total.copy(
          count = total.count + stage.count,
          totalNanos = total.totalNanos + stage.nanos,
          maxNanos = Math.max(total.maxNanos, stage.nanos)
        )
      )
    }
  }

  def due(now: Long, rate: Int): Boolean = now - sentAt >= SessionState.Second / rate

  def take(now: Long): Perf = {
    val perf = Perf(tick = tick, ticks = ticks, inputNanos = inputNanos, stepNanos = stepNanos, stages = stages.values.toVector)
    stages.clear()
    ticks = 0
    inputNanos = 0L
    stepNanos = 0L
    sentAt = now
    perf
  }
}
