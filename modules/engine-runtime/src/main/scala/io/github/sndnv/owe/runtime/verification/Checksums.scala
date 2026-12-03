package io.github.sndnv.owe.runtime.verification

import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.protocol.save.SaveHeader
import io.github.sndnv.owe.runtime.save.SaveSections
import io.github.sndnv.owe.simulation.Simulation
import scalapb.GeneratedMessage

import java.util.zip.CRC32C
import scala.collection.immutable.SortedMap

final case class Checksums(tick: Tick, subsystems: SortedMap[String, Long])

object Checksums {
  def of(simulation: Simulation): Checksums = {
    val state = simulation.snapshot()
    val save = SaveSections.toSave(SaveHeader(seed = state.seed), state)
    Checksums(
      tick = Tick(save.tick),
      subsystems = SortedMap.from(
        Seq("seed" -> checksum(save.getHeader), "allocator" -> checksum(save.getAllocator)) ++
          save.spaces.map(space => s"space/${space.id}" -> checksum(space)) ++
          save.entityTypes.map(entityType => s"entity-type/${entityType.name}" -> checksum(entityType))
      )
    )
  }

  private def checksum(section: GeneratedMessage): Long = {
    val algorithm = CRC32C()
    algorithm.update(section.toByteArray)
    algorithm.getValue
  }
}
