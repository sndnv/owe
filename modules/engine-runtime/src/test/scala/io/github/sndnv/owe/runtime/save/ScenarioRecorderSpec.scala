package io.github.sndnv.owe.runtime.save

import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.runtime.replay.Goldens
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.nio.file.Files
import java.nio.file.Path
import java.util.Comparator
import scala.util.Using

class ScenarioRecorderSpec extends AnyFlatSpec with Matchers {
  import ScenarioRecorderSpec.withDirectory

  "A scenario recorder" should "write the initial saves of the transit and town goldens" in {
    withDirectory { directory =>
      ScenarioRecorder.main(Array(directory.resolve("scenarios").toString))

      ScenarioRecorder.Scenarios.map(_.name) shouldBe Seq("testbed-transit", "testbed-town")
      ScenarioRecorder.Scenarios.foreach { golden =>
        val bytes = Files.readAllBytes(directory.resolve("scenarios").resolve(s"${golden.name}.save"))
        val loaded = golden.format.read(bytes = bytes, module = golden.module(), settings = Goldens.settings)

        bytes shouldBe Goldens.load(golden).getInitial.toByteArray
        loaded.behaviorChanged shouldBe false
        loaded.simulation.tick shouldBe Tick(0L)
      }
    }
  }

  it should "write nothing if a scenario already exists" in {
    withDirectory { directory =>
      Files.write(directory.resolve("testbed-town.save"), Array[Byte](1, 2, 3))

      val existing = intercept[IllegalArgumentException](ScenarioRecorder.record(directory))

      existing.getMessage should include("testbed-town.save")
      Files.exists(directory.resolve("testbed-transit.save")) shouldBe false
      Files.readAllBytes(directory.resolve("testbed-town.save")) shouldBe Array[Byte](1, 2, 3)
    }
  }

  it should "refuse more than one directory" in {
    an[IllegalArgumentException] should be thrownBy ScenarioRecorder.main(Array("first", "second"))
  }
}

object ScenarioRecorderSpec {
  def withDirectory[A](test: Path => A): A = {
    val directory = Files.createTempDirectory("owe-scenarios-")
    try test(directory)
    finally {
      Using.resource(Files.walk(directory))(_.sorted(Comparator.reverseOrder()).forEach(Files.delete))
    }
  }
}
