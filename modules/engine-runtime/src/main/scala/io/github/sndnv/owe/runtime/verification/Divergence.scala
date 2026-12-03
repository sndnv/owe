package io.github.sndnv.owe.runtime.verification

import io.github.sndnv.owe.api.core.Tick

final case class Divergence(tick: Tick, subsystems: Vector[String])

object Divergence {
  def find(expected: Seq[Checksums], actual: Seq[Checksums]): Option[Divergence] = {
    require(
      expected.map(_.tick) == actual.map(_.tick),
      s"Expected checksums for [${expected.size}] ticks and actual checksums for [${actual.size}] ticks do not cover the same ticks"
    )
    expected.iterator.zip(actual).map((expectedAtTick, actualAtTick) => between(expectedAtTick, actualAtTick)).collectFirst {
      case Some(divergence) => divergence
    }
  }

  def between(expected: Checksums, actual: Checksums): Option[Divergence] = {
    require(
      expected.tick == actual.tick,
      s"Expected checksums for tick [${expected.tick.value}] cannot be compared with actual checksums for tick [${actual.tick.value}]"
    )
    val differing = (expected.subsystems.keySet ++ actual.subsystems.keySet).toVector.filter { subsystem =>
      expected.subsystems.get(subsystem) != actual.subsystems.get(subsystem)
    }
    Option.when(differing.nonEmpty)(Divergence(expected.tick, differing))
  }
}
