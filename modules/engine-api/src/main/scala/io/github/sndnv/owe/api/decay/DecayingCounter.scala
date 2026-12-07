package io.github.sndnv.owe.api.decay

import io.github.sndnv.owe.api.core.Tick

object DecayingCounter {
  def value(level: Int, since: Tick, now: Tick, decay: Decay): Int =
    Math.max(0L, level.toLong - decay.boundaries(since, now)).toInt

  def add(level: Int, since: Tick, now: Tick, decay: Decay, delta: Int, cap: Int): Int =
    Math.min(cap.toLong, value(level = level, since = since, now = now, decay = decay).toLong + delta.toLong).toInt
}
