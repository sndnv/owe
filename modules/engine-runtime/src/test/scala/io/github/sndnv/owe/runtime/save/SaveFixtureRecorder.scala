package io.github.sndnv.owe.runtime.save

import io.github.sndnv.owe.game.testbed.TestbedModule

import java.nio.file.Files
import java.nio.file.Path
import java.nio.file.StandardOpenOption

object SaveFixtureRecorder {
  def main(args: Array[String]): Unit = {
    val directory = Path.of(args.headOption.getOrElse("modules/engine-runtime/src/test/resources/saves"))
    val fixtures = Vector(
      directory.resolve("crates-v1.save") -> SaveFormat.Current.write(SaveScenarios.crates()),
      directory.resolve("testbed-v1.save") -> SaveFormat.Current.write(SaveScenarios.testbed(TestbedModule(clusters = 2)))
    )
    val existing = fixtures.map(_._1).filter(Files.exists(_))
    require(existing.isEmpty, s"Fixtures [${existing.mkString(", ")}] already exist; nothing was written")
    Files.createDirectories(directory)
    fixtures.foreach((file, bytes) => Files.write(file, bytes, StandardOpenOption.CREATE_NEW): Unit)
  }
}
