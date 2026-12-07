package io.github.sndnv.owe.runtime.map

import io.github.sndnv.owe.api.core.SpaceId
import io.github.sndnv.owe.runtime.save.Plots
import io.github.sndnv.owe.runtime.verification.Sheds

import java.nio.file.Files
import java.nio.file.Path
import java.nio.file.StandardOpenOption
import scala.collection.immutable.SortedMap

object MapFixtureRecorder {
  def main(args: Array[String]): Unit = {
    val directory = Path.of(args.headOption.getOrElse("modules/engine-runtime/src/test/resources/maps"))
    val fixtures = Vector(
      directory.resolve("plots-v2.map") -> MapFormat.write(Plots().id, SortedMap(SpaceId(0) -> Plots.Terrain)),
      directory.resolve("sheds-v2.map") -> MapFormat.write(Sheds().id, SortedMap(SpaceId(0) -> Sheds.Yard))
    )
    val existing = fixtures.map(_._1).filter(Files.exists(_))
    require(existing.isEmpty, s"Fixtures [${existing.mkString(", ")}] already exist; nothing was written")
    Files.createDirectories(directory)
    fixtures.foreach((file, bytes) => Files.write(file, bytes, StandardOpenOption.CREATE_NEW): Unit)
  }
}
