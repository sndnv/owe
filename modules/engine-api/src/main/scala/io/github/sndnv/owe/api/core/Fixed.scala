package io.github.sndnv.owe.api.core

import java.math.BigDecimal
import java.math.RoundingMode
import scala.annotation.targetName

opaque type Fixed = Int

object Fixed {
  private val FractionBits: Int = 16

  def fromInt(value: Int): Fixed =
    Math.toIntExact(value.toLong << FractionBits)

  def fromRaw(raw: Int): Fixed = raw

  def ratio(numerator: Int, denominator: Int): Fixed =
    Math.toIntExact(Math.floorDiv(numerator.toLong << FractionBits, denominator.toLong))

  def parse(text: String): Fixed =
    try BigDecimal(text).multiply(BigDecimal.valueOf(1L << FractionBits)).setScale(0, RoundingMode.FLOOR).intValueExact()
    catch {
      case _: NumberFormatException | _: ArithmeticException =>
        throw IllegalArgumentException(
          s"Fixed value must be a number in [${Int.MinValue >> FractionBits}, ${(Int.MaxValue >> FractionBits) + 1}) but [$text] provided"
        )
    }

  extension (a: Fixed) {
    def raw: Int = a
    def toInt: Int = a >> FractionBits
    def +(b: Fixed): Fixed = Math.addExact(a, b)
    def -(b: Fixed): Fixed = Math.subtractExact(a, b)
    def unary_- : Fixed = Math.negateExact(a)
    def *(b: Fixed): Fixed = Math.toIntExact((a.toLong * b.toLong) >> FractionBits)
    @targetName("timesInt")
    def *(b: Int): Fixed = Math.multiplyExact(a, b)
    def /(b: Fixed): Fixed = Math.toIntExact(Math.floorDiv(a.toLong << FractionBits, b.toLong))
    def <(b: Fixed): Boolean = a < b
    def <=(b: Fixed): Boolean = a <= b
    def >(b: Fixed): Boolean = a > b
    def >=(b: Fixed): Boolean = a >= b
    def min(b: Fixed): Fixed = Math.min(a, b)
    def max(b: Fixed): Fixed = Math.max(a, b)
  }
}
