package io.github.sndnv.owe.runtime.save

import java.nio.file.Files
import java.nio.file.Path
import java.nio.file.StandardOpenOption

object SaveFixtureRecorder {
  def main(args: Array[String]): Unit = {
    val directory = Path.of(args.headOption.getOrElse("modules/engine-runtime/src/test/resources/saves"))
    val fixtures = Vector(directory.resolve("trails-v3.save") -> SaveFormat.Current.write(SaveScenarios.trails()))
    val existing = fixtures.map(_._1).filter(Files.exists(_))
    require(existing.isEmpty, s"Fixtures [${existing.mkString(", ")}] already exist; nothing was written")
    Files.createDirectories(directory)
    fixtures.foreach((file, bytes) => Files.write(file, bytes, StandardOpenOption.CREATE_NEW): Unit)
  }
}
