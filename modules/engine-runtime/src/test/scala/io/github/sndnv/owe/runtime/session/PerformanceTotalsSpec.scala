package io.github.sndnv.owe.runtime.session

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.concurrent.duration.*

class PerformanceTotalsSpec extends AnyFlatSpec with Matchers {
  "PerformanceTotals" should "be due once the interval of the rate has passed since the last report" in {
    val totals = PerformanceTotals()
    val sent = 5.seconds.toNanos

    totals.take(now = sent): Unit

    totals.due(now = sent + 100.millis.toNanos - 1L, rate = 10) shouldBe false
    totals.due(now = sent + 100.millis.toNanos, rate = 10) shouldBe true
    totals.due(now = sent + 50.millis.toNanos, rate = 20) shouldBe true
  }
}
