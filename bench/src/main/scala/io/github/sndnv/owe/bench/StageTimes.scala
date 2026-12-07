package io.github.sndnv.owe.bench

import io.github.sndnv.owe.api.core.SpaceId
import io.github.sndnv.owe.simulation.tick.TickObserver
import io.github.sndnv.owe.simulation.tick.TickStage

import java.util.Arrays

final class StageTimes extends TickObserver {
  private val nanos: Array[Long] = new Array[Long](TickStage.values.length)
  private val counts: Array[Long] = new Array[Long](TickStage.values.length)
  private var begin: Long = 0L
  private var ticks: Long = 0L

  override def started(space: SpaceId, stage: TickStage): Unit =
    begin = System.nanoTime()

  override def finished(space: SpaceId, stage: TickStage, count: Int): Unit = {
    nanos(stage.ordinal) += System.nanoTime() - begin
    counts(stage.ordinal) += count.toLong
  }

  def ticked(): Unit = ticks += 1L

  def isEmpty: Boolean = ticks == 0L

  def reset(): Unit = {
    Arrays.fill(nanos, 0L)
    Arrays.fill(counts, 0L)
    ticks = 0L
  }

  def report(): String = {
    val rows = TickStage.values.toSeq.map { stage =>
      f"  ${stage.toString}%-22s ${nanos(stage.ordinal).toDouble / ticks / 1e6}%9.4f ms ${counts(stage.ordinal).toDouble / ticks}%12.1f"
    }
    val total = nanos.sum.toDouble / ticks / 1e6
    (f"  stages over [$ticks] ticks (ms per tick, count per tick); total ${total}%.4f ms" +: rows).mkString("\n")
  }
}
