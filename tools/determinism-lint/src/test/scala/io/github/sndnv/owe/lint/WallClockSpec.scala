package io.github.sndnv.owe.lint

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.quoted.Expr
import scala.quoted.Quotes

class WallClockSpec extends AnyFlatSpec with Matchers {
  "A WallClock wart" should "reject System.currentTimeMillis" in {
    errors('{ System.currentTimeMillis() }) shouldBe rejected
  }

  it should "reject System.nanoTime" in {
    errors('{ System.nanoTime() }) shouldBe rejected
  }

  it should "reject java.time now calls" in {
    errors('{ java.time.Instant.now() }) shouldBe rejected
    errors('{ java.time.LocalDateTime.now() }) shouldBe rejected
    errors('{ java.time.chrono.IsoChronology.INSTANCE.dateNow() }) shouldBe rejected
  }

  it should "reject clocks" in {
    errors('{ java.time.Clock.systemUTC() }) shouldBe rejected
  }

  it should "reject java.util.Date and java.util.Calendar" in {
    errors('{ new java.util.Date() }) shouldBe rejected
    errors('{ java.util.Calendar.getInstance() }) shouldBe rejected
  }

  it should "allow fixed points in time" in {
    errors('{ java.time.Instant.ofEpochSecond(0L) }) shouldBe empty
  }

  private def errors(code: Quotes ?=> Expr[Any]): List[String] =
    WartCheck.errors(WallClock)(code)

  private val rejected = WartCheck.rejection(WallClock)
}
