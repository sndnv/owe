package io.github.sndnv.owe.simulation.scheduling

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class LongBufferSpec extends AnyFlatSpec with Matchers {
  "A LongBuffer" should "keep its values in insertion order, growing as needed" in {
    val buffer = LongBuffer(initialCapacity = 1)

    (1L to 5L).foreach(buffer.add)

    buffer.size shouldBe 5
    (0 until buffer.size).map(buffer(_)).toList shouldBe List(1L, 2L, 3L, 4L, 5L)
  }

  it should "be reusable after being cleared" in {
    val buffer = LongBuffer(initialCapacity = 2)

    buffer.add(1L)
    buffer.clear()
    buffer.add(7L)

    buffer.size shouldBe 1
    buffer(0) shouldBe 7L
  }
}
