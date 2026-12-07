package io.github.sndnv.owe.api.log

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.mutable

class SimulationLogSpec extends AnyFlatSpec with Matchers {
  "A SimulationLog" should "write messages at enabled levels" in {
    val log = SimulationLogSpec.Recording(levels = LogLevel.values.toSet)

    log.trace("first")
    log.debug("second")
    log.info("third")
    log.warning("fourth")
    log.error("fifth")

    log.written.toList shouldBe List(
      LogLevel.Trace -> "first",
      LogLevel.Debug -> "second",
      LogLevel.Info -> "third",
      LogLevel.Warning -> "fourth",
      LogLevel.Error -> "fifth"
    )
  }

  it should "neither write nor build messages at disabled levels" in {
    val log = SimulationLogSpec.Recording(levels = Set.empty)
    var built = 0
    def message(): String = {
      built += 1
      "message"
    }

    log.trace(message())
    log.debug(message())
    log.info(message())
    log.warning(message())
    log.error(message())

    log.written shouldBe empty
    built shouldBe 0
  }
}

object SimulationLogSpec {
  final class Recording(levels: Set[LogLevel]) extends SimulationLog {
    val written: mutable.ArrayBuffer[(LogLevel, String)] = mutable.ArrayBuffer.empty

    override protected def enabled(level: LogLevel): Boolean = levels.contains(level)

    override protected def write(level: LogLevel, message: String): Unit = written += (level -> message): Unit
  }
}
