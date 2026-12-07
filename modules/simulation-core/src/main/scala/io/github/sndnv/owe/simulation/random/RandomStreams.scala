package io.github.sndnv.owe.simulation.random

import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.random.RandomPurpose
import io.github.sndnv.owe.api.random.RandomStream

import scala.collection.mutable

private[simulation] final class RandomStreams(seed: Long, declared: Seq[RandomPurpose]) {
  private var tick: Tick = Tick(0L)
  private var subject: Long = 0L
  private var stage: Int = 0
  private val purposes: mutable.ArrayBuffer[RandomPurpose] = mutable.ArrayBuffer.empty
  private val streams: mutable.ArrayBuffer[RandomStream] = mutable.ArrayBuffer.empty

  def reset(tick: Tick, subject: Long, stage: Int): Unit = {
    this.tick = tick
    this.subject = subject
    this.stage = stage
    purposes.clear()
    streams.clear()
  }

  def get(purpose: RandomPurpose): RandomStream = {
    val existing = purposes.indexOf(purpose)
    if (existing >= 0) streams(existing)
    else {
      require(declared.contains(purpose), s"Random purpose [${purpose.name}] is not declared by the module")
      val stream = PhiloxRandomStream(seed = seed, tick = tick, subject = subject, stage = stage, purpose = purpose)
      purposes += purpose
      streams += stream
      stream
    }
  }
}
