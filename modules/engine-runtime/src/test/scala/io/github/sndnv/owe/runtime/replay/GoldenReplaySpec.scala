package io.github.sndnv.owe.runtime.replay

import io.github.sndnv.owe.api.core.SpaceId
import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.log.LogLevel
import io.github.sndnv.owe.game.testbed.TestbedModule
import io.github.sndnv.owe.game.testbed.TestbedParameters
import io.github.sndnv.owe.runtime.save.SaveFormat
import io.github.sndnv.owe.runtime.verification.Divergence
import io.github.sndnv.owe.runtime.verification.Perturbed
import io.github.sndnv.owe.simulation.log.LogSink
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.mutable

class GoldenReplaySpec extends AnyFlatSpec with Matchers {
  import GoldenReplaySpec.CapturingSink

  for {
    golden <- Goldens.all
    partitions <- 1 to 4
    heavyInterval <- Seq(None, Some(7L))
  }
    s"Golden replay [${golden.name}]" should s"match with [$partitions] partitions and heavy mode [${heavyInterval.isDefined}]" in {
      ReplayRunner.run(
        Goldens.load(golden),
        SaveFormat.Current,
        () => golden.module(),
        Goldens.settings.copy(partitions = partitions),
        heavyInterval
      ) shouldBe None
    }

  "Golden replays" should "fail when the testbed's behavior changes" in {
    val golden = Goldens.all.head

    val divergence = ReplayRunner.run(
      Goldens.load(golden),
      SaveFormat.Current,
      () => TestbedModule(golden.clusters, TestbedParameters(fieldInterval = 6L)),
      Goldens.settings
    )

    divergence shouldBe Some(Divergence(Tick(2L), Vector("space/0")))
  }

  they should "match with every log level enabled" in {
    val sink = CapturingSink(LogLevel.Trace)

    Goldens.all.foreach { golden =>
      ReplayRunner.run(
        Goldens.load(golden),
        SaveFormat.Current,
        () => golden.module(),
        Goldens.settings.copy(logSink = sink)
      ) shouldBe None
    }

    sink.lines.count(_.contains(" census ")) should be > 0
    sink.lines.count(_.contains(" harvest ")) should be > 0
  }

  they should "be rejected after a behavior version change" in {
    val golden = Goldens.all.head

    an[IllegalArgumentException] should be thrownBy ReplayRunner.run(
      Goldens.load(golden),
      SaveFormat.Current,
      () => Perturbed(golden.module(), at = Tick(0L), behavior = Some(2)),
      Goldens.settings
    )
  }
}

object GoldenReplaySpec {
  final class CapturingSink(minimum: LogLevel) extends LogSink {
    val lines: mutable.ListBuffer[String] = mutable.ListBuffer.empty

    override def enabled(level: LogLevel): Boolean = level.ordinal >= minimum.ordinal

    override def write(level: LogLevel, tick: Tick, space: SpaceId, entity: EntityId, message: String): Unit =
      lines += s"$level ${tick.value} ${space.value} ${entity.value} $message"
  }
}
