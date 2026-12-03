package io.github.sndnv.owe.simulation.random

import io.github.sndnv.owe.api.core.Fixed
import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.random.RandomPurpose
import io.github.sndnv.owe.api.random.RandomStream
import org.apache.commons.rng.core.source64.Philox4x64

final class PhiloxRandomStream(seed: Long, tick: Tick, subject: Long, stage: Int, purpose: RandomPurpose) extends RandomStream {
  private val generator = new Philox4x64(Array(seed, purpose.key, 0L, tick.value, subject, stage.toLong))

  override def nextInt(bound: Int): Int = generator.nextInt(bound)

  override def nextLong(): Long = generator.nextLong()

  override def nextBoolean(): Boolean = generator.nextBoolean()

  override def nextFixed(): Fixed = Fixed.fromRaw(generator.nextInt() >>> 16)
}
