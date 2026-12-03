package io.github.sndnv.owe.lint

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.quoted.Expr
import scala.quoted.Quotes

class FloatingPointSpec extends AnyFlatSpec with Matchers {
  "A FloatingPoint wart" should "reject Double values" in {
    errors('{ 1.0 }) shouldBe rejected
  }

  it should "reject Float values" in {
    errors('{ 1.0f }) shouldBe rejected
  }

  it should "reject boxed floating point values" in {
    errors('{ java.lang.Double.valueOf(1L.toString) }) shouldBe rejected
  }

  it should "reject floating point parameters" in {
    errors('{ (value: Double) => value.toInt }) shouldBe rejected
  }

  it should "allow integral values" in {
    errors('{ List(1, 2L).map(_ + 1) }) shouldBe empty
  }

  private def errors(code: Quotes ?=> Expr[Any]): List[String] =
    WartCheck.errors(FloatingPoint)(code)

  private val rejected = WartCheck.rejection(FloatingPoint)
}
