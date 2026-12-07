package io.github.sndnv.owe.api.core

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class FixedSpec extends AnyFlatSpec with Matchers {
  "A Fixed value" should "be created from integers" in {
    Fixed.fromInt(3).raw shouldBe (3 << 16)
    Fixed.fromInt(-3).raw shouldBe (-3 << 16)
    Fixed.fromInt(3).toInt shouldBe 3
    Fixed.fromInt(Short.MaxValue).toInt shouldBe Short.MaxValue
    Fixed.fromInt(Short.MinValue).toInt shouldBe Short.MinValue
  }

  it should "reject integers outside of its range" in {
    an[ArithmeticException] should be thrownBy Fixed.fromInt(Short.MaxValue + 1)
    an[ArithmeticException] should be thrownBy Fixed.fromInt(Short.MinValue - 1)
  }

  it should "be created from raw values" in {
    Fixed.fromRaw(1).raw shouldBe 1
  }

  it should "be parsed from decimal text, rounding toward negative infinity" in {
    Fixed.parse("0.25") shouldBe Fixed.ratio(1, 4)
    Fixed.parse("3") shouldBe Fixed.fromInt(3)
    Fixed.parse("-1.5") shouldBe Fixed.ratio(-3, 2)
    Fixed.parse("0.1").raw shouldBe 6553
    Fixed.parse("-0.1").raw shouldBe -6554
    Fixed.parse("-32768").raw shouldBe Int.MinValue
  }

  it should "reject text that is not a number within its range" in {
    the[IllegalArgumentException] thrownBy Fixed.parse("a quarter") should have message
      "Fixed value must be a number in [-32768, 32768) but [a quarter] provided"
    the[IllegalArgumentException] thrownBy Fixed.parse("32768") should have message
      "Fixed value must be a number in [-32768, 32768) but [32768] provided"
    an[IllegalArgumentException] should be thrownBy Fixed.parse("-32768.00001")
  }

  it should "be created from ratios, rounding toward negative infinity" in {
    Fixed.ratio(1, 2).raw shouldBe 32768
    Fixed.ratio(1, 3).raw shouldBe 21845
    Fixed.ratio(-1, 3).raw shouldBe -21846
    Fixed.ratio(1, -3).raw shouldBe -21846
  }

  it should "reject invalid ratios" in {
    an[ArithmeticException] should be thrownBy Fixed.ratio(1, 0)
    an[ArithmeticException] should be thrownBy Fixed.ratio(Short.MaxValue + 1, 1)
  }

  it should "convert to integers, rounding toward negative infinity" in {
    Fixed.ratio(3, 2).toInt shouldBe 1
    Fixed.ratio(-1, 2).toInt shouldBe -1
    Fixed.ratio(-3, 2).toInt shouldBe -2
  }

  it should "support addition and subtraction" in {
    Fixed.ratio(3, 2) + Fixed.ratio(1, 4) shouldBe Fixed.ratio(7, 4)
    Fixed.ratio(3, 2) - Fixed.fromInt(2) shouldBe Fixed.ratio(-1, 2)
  }

  it should "reject addition and subtraction overflows" in {
    an[ArithmeticException] should be thrownBy (Fixed.fromRaw(Int.MaxValue) + Fixed.fromRaw(1))
    an[ArithmeticException] should be thrownBy (Fixed.fromRaw(Int.MinValue) - Fixed.fromRaw(1))
  }

  it should "support negation" in {
    -Fixed.fromInt(2) shouldBe Fixed.fromInt(-2)
    an[ArithmeticException] should be thrownBy -Fixed.fromRaw(Int.MinValue)
  }

  it should "support multiplication, rounding toward negative infinity" in {
    Fixed.ratio(3, 2) * Fixed.ratio(3, 2) shouldBe Fixed.ratio(9, 4)
    Fixed.ratio(-3, 2) * Fixed.ratio(3, 2) shouldBe Fixed.ratio(-9, 4)
    Fixed.fromRaw(1) * Fixed.fromRaw(1) shouldBe Fixed.fromRaw(0)
    Fixed.fromRaw(-1) * Fixed.fromRaw(1) shouldBe Fixed.fromRaw(-1)
  }

  it should "support multiplication by integers" in {
    Fixed.ratio(3, 2) * 4 shouldBe Fixed.fromInt(6)
    Fixed.ratio(3, 2) * -4 shouldBe Fixed.fromInt(-6)
  }

  it should "reject multiplication overflows" in {
    an[ArithmeticException] should be thrownBy (Fixed.fromInt(200) * Fixed.fromInt(200))
    an[ArithmeticException] should be thrownBy (Fixed.fromInt(20000) * 2)
  }

  it should "support division, rounding toward negative infinity" in {
    Fixed.fromInt(9) / Fixed.fromInt(4) shouldBe Fixed.ratio(9, 4)
    Fixed.fromInt(-1) / Fixed.fromInt(3) shouldBe Fixed.ratio(-1, 3)
    Fixed.fromInt(1) / Fixed.fromInt(-3) shouldBe Fixed.ratio(-1, 3)
  }

  it should "reject invalid divisions" in {
    an[ArithmeticException] should be thrownBy (Fixed.fromInt(1) / Fixed.fromRaw(0))
    an[ArithmeticException] should be thrownBy (Fixed.fromInt(20000) / Fixed.ratio(1, 2))
  }

  it should "support comparisons" in {
    val low = Fixed.ratio(1, 4)
    val high = Fixed.ratio(1, 2)

    low < high shouldBe true
    high < low shouldBe false
    low < low shouldBe false
    low <= low shouldBe true
    low <= high shouldBe true
    high <= low shouldBe false
    high > low shouldBe true
    low > high shouldBe false
    high > high shouldBe false
    high >= high shouldBe true
    high >= low shouldBe true
    low >= high shouldBe false
    low.min(high) shouldBe low
    low.max(high) shouldBe high
  }
}
