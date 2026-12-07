package io.github.sndnv.owe.simulation.random

import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.random.RandomPurpose
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class RandomStreamsSpec extends AnyFlatSpec with Matchers {
  "RandomStreams" should "continue each purpose's stream when purposes alternate" in {
    val streams = RandomStreams(seed = 1L, declared = Seq(first, second))
    streams.reset(tick = Tick(3L), subject = 5L, stage = 0)

    val drawn = List(
      streams.get(first).nextLong(),
      streams.get(second).nextLong(),
      streams.get(first).nextLong(),
      streams.get(second).nextLong()
    )

    val expectedFirst = PhiloxRandomStream(seed = 1L, tick = Tick(3L), subject = 5L, stage = 0, purpose = first)
    val expectedSecond = PhiloxRandomStream(seed = 1L, tick = Tick(3L), subject = 5L, stage = 0, purpose = second)

    drawn shouldBe List(expectedFirst.nextLong(), expectedSecond.nextLong(), expectedFirst.nextLong(), expectedSecond.nextLong())
  }

  private val first = RandomPurpose("test.first")
  private val second = RandomPurpose("test.second")
}
