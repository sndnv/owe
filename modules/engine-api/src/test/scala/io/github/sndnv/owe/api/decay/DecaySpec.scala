package io.github.sndnv.owe.api.decay

import com.typesafe.config.ConfigException
import com.typesafe.config.ConfigFactory
import io.github.sndnv.owe.api.core.Tick
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class DecaySpec extends AnyFlatSpec with Matchers {
  "A periodic Decay" should "count the boundaries in an interval, including its start and excluding its end" in {
    val decay = Decay.Periodic(cadence = 10L, offset = 3L)

    decay.boundaries(from = Tick(0L), until = Tick(3L)) shouldBe 0L
    decay.boundaries(from = Tick(0L), until = Tick(4L)) shouldBe 1L
    decay.boundaries(from = Tick(3L), until = Tick(4L)) shouldBe 1L
    decay.boundaries(from = Tick(4L), until = Tick(13L)) shouldBe 0L
    decay.boundaries(from = Tick(4L), until = Tick(14L)) shouldBe 1L
    decay.boundaries(from = Tick(0L), until = Tick(100L)) shouldBe 10L
    decay.boundaries(from = Tick(5L), until = Tick(5L)) shouldBe 0L
  }

  it should "reject non-positive cadences" in {
    an[IllegalArgumentException] should be thrownBy Decay.Periodic(cadence = 0L, offset = 0L)
  }

  it should "reject offsets outside of its cadence" in {
    an[IllegalArgumentException] should be thrownBy Decay.Periodic(cadence = 10L, offset = -1L)
    an[IllegalArgumentException] should be thrownBy Decay.Periodic(cadence = 10L, offset = 10L)
  }

  it should "reject intervals that end before they start" in {
    an[IllegalArgumentException] should be thrownBy Decay.Periodic(cadence = 10L, offset = 0L).boundaries(Tick(5L), Tick(4L))
  }

  "A Decay that never happens" should "have no boundaries" in {
    Decay.Never.boundaries(from = Tick(0L), until = Tick(1000L)) shouldBe 0L
  }

  "A Decay" should "be read from config" in {
    Decay(ConfigFactory.parseString("type = never")) shouldBe Decay.Never
    Decay(ConfigFactory.parseString("type = periodic, cadence = 10, offset = 3")) shouldBe Decay.Periodic(
      cadence = 10L,
      offset = 3L
    )
  }

  it should "reject unknown or incomplete config" in {
    an[IllegalArgumentException] should be thrownBy Decay(ConfigFactory.parseString("type = sometimes"))
    an[IllegalArgumentException] should be thrownBy Decay(ConfigFactory.parseString("type = periodic, cadence = 10, offset = 10"))
    a[ConfigException.Missing] should be thrownBy Decay(ConfigFactory.parseString("type = periodic, cadence = 10"))
    a[ConfigException.Missing] should be thrownBy Decay(ConfigFactory.empty())
    an[IllegalArgumentException] should be thrownBy Decay(
      ConfigFactory.parseString("type = periodic, cadence = 10.5, offset = 3")
    )
    an[IllegalArgumentException] should be thrownBy Decay(
      ConfigFactory.parseString("type = periodic, cadence = 10, offset = 3.5")
    )
  }

  "A DecayingCounter" should "match a counter decremented on every boundary" in {
    val mismatches =
      for {
        cadence <- 1L to 5L
        offset <- 0L until cadence
        since <- 0L to 20L
        now <- since to 40L
        level <- 0 to 5
        actual = DecayingCounter.value(
          level = level,
          since = Tick(since),
          now = Tick(now),
          decay = Decay.Periodic(cadence, offset)
        )
        expected = decrementedOnEveryBoundary(level = level, since = since, now = now, cadence = cadence, offset = offset)
        if actual != expected
      } yield (cadence, offset, since, now, level, actual, expected)

    mismatches shouldBe empty
  }

  it should "not decay when its decay never happens" in {
    DecayingCounter.value(level = 4, since = Tick(0L), now = Tick(1000L), decay = Decay.Never) shouldBe 4
  }

  it should "add to its decayed value, up to a cap" in {
    val decay = Decay.Periodic(cadence = 10L, offset = 0L)

    DecayingCounter.add(level = 5, since = Tick(0L), now = Tick(25L), decay = decay, delta = 1, cap = 4) shouldBe 3
    DecayingCounter.add(level = 5, since = Tick(0L), now = Tick(25L), decay = decay, delta = 3, cap = 4) shouldBe 4
    DecayingCounter.add(level = 1, since = Tick(0L), now = Tick(25L), decay = decay, delta = 2, cap = 4) shouldBe 2
  }

  private def decrementedOnEveryBoundary(level: Int, since: Long, now: Long, cadence: Long, offset: Long): Int =
    (since until now).foldLeft(level) { (current, tick) =>
      if (tick % cadence == offset) Math.max(0, current - 1) else current
    }
}
