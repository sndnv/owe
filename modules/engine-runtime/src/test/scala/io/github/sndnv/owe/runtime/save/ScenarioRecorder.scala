package io.github.sndnv.owe.runtime.save

import io.github.sndnv.owe.runtime.replay.Goldens

import java.nio.file.Files
import java.nio.file.Path
import java.nio.file.StandardOpenOption

object ScenarioRecorder {
  val Scenarios: Seq[Goldens.Golden] = Seq(Goldens.transit, Goldens.town)

  def main(args: Array[String]): Unit = {
    require(args.length <= 1, s"Usage: ScenarioRecorder [directory] but [${args.mkString(" ")}] provided; nothing was written")
    record(Path.of(args.headOption.getOrElse("modules/app/src/main/resources/owe/scenarios")))
  }

  def record(directory: Path): Unit = {
    val scenarios = Scenarios.map(golden => directory.resolve(s"${golden.name}.save") -> golden)
    val existing = scenarios.map(_._1).filter(Files.exists(_))
    require(existing.isEmpty, s"Scenarios [${existing.mkString(", ")}] already exist; nothing was written")
    Files.createDirectories(directory)
    scenarios.foreach { (file, golden) =>
      Files.write(file, Goldens.load(golden).getInitial.toByteArray, StandardOpenOption.CREATE_NEW): Unit
    }
  }
}
