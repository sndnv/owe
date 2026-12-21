package io.github.sndnv.owe.api.text

import io.github.sndnv.owe.api.core.Fixed
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class TextRefSpec extends AnyFlatSpec with Matchers {
  "A TextRef" should "hold a key and its typed arguments" in {
    TextRef(key = "owe.rejection.no-route").args shouldBe Vector.empty

    val nested = TextRef(key = "condition.free")
    TextRef(
      key = "testbed.amount",
      args = Vector(TextArg.Number(3L), TextArg.Decimal(Fixed.ratio(numerator = 3, denominator = 2)), TextArg.Text(nested))
    ).args.last shouldBe TextArg.Text(nested)
  }

  it should "reject an empty key" in {
    the[IllegalArgumentException] thrownBy TextRef(key = "") should have message
      "requirement failed: Text key must not be empty"
  }
}
