package io.github.sndnv.owe.simulation.random

import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.random.RandomPurpose
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class PhiloxRandomStreamSpec extends AnyFlatSpec with Matchers {
  "A PhiloxRandomStream" should "produce pinned values for fixed inputs" in {
    stream().longs(count = 3) shouldBe List(-3096596797553627384L, 4981988614043607463L, 6190956708995794055L)
  }

  it should "produce the same values for the same inputs" in {
    stream().longs(count = 16) shouldBe stream().longs(count = 16)
  }

  it should "produce different values when any input changes" in {
    val original = stream().longs(count = 4)

    stream(seed = 2L).longs(count = 4) should not be original
    stream(tick = Tick(3L)).longs(count = 4) should not be original
    stream(entity = EntityId(index = 4, generation = 0)).longs(count = 4) should not be original
    stream(entity = EntityId(index = 3, generation = 1)).longs(count = 4) should not be original
    stream(purpose = RandomPurpose("other-purpose")).longs(count = 4) should not be original
    stream(stage = 1).longs(count = 4) should not be original
  }

  it should "not overlap with the streams of nearby ticks and entities" in {
    val original = stream().longs(count = 64).toSet

    original.intersect(stream(tick = Tick(3L)).longs(count = 64).toSet) shouldBe empty
    original.intersect(stream(entity = EntityId(index = 4, generation = 0)).longs(count = 64).toSet) shouldBe empty
  }

  it should "produce bounded integers" in {
    val random = stream()
    val values = List.fill(1000)(random.nextInt(bound = 6))

    values.toSet shouldBe (0 until 6).toSet
  }

  it should "reject non-positive bounds" in {
    an[IllegalArgumentException] should be thrownBy stream().nextInt(bound = 0)
  }

  it should "produce booleans" in {
    val random = stream()

    List.fill(64)(random.nextBoolean()).toSet shouldBe Set(true, false)
  }

  it should "produce fixed point values in [0, 1)" in {
    val random = stream()
    val values = List.fill(1000)(random.nextFixed().raw)

    values.min should be >= 0
    values.max should be < (1 << 16)
  }

  extension (random: PhiloxRandomStream) private def longs(count: Int): List[Long] = List.fill(count)(random.nextLong())

  private def stream(
    seed: Long = 1L,
    tick: Tick = Tick(2L),
    entity: EntityId = EntityId(index = 3, generation = 0),
    stage: Int = 0,
    purpose: RandomPurpose = RandomPurpose("test-purpose")
  ): PhiloxRandomStream =
    new PhiloxRandomStream(seed = seed, tick = tick, subject = entity.value, stage = stage, purpose = purpose)
}
