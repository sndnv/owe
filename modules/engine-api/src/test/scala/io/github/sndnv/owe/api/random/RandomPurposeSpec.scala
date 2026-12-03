package io.github.sndnv.owe.api.random

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class RandomPurposeSpec extends AnyFlatSpec with Matchers {
  "A RandomPurpose" should "derive its key from the hash code of its name" in {
    RandomPurpose("a").key shouldBe 97L
    RandomPurpose("test-purpose").key shouldBe RandomPurpose("test-purpose").key
    RandomPurpose("test-purpose").key should not be RandomPurpose("other-purpose").key
  }
}
