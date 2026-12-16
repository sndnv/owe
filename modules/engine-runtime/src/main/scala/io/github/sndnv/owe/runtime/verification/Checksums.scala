package io.github.sndnv.owe.runtime.verification

import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.protocol.save.MapSection
import io.github.sndnv.owe.protocol.save.SaveHeader
import io.github.sndnv.owe.protocol.save.SpaceSection
import io.github.sndnv.owe.runtime.save.SaveSections
import io.github.sndnv.owe.simulation.Simulation
import io.github.sndnv.owe.simulation.map.LayerRegistry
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
          save.spaces.map(space => s"space/${space.id}" -> checksum(space.clearMap.clearUndo.clearMovement)) ++
          save.spaces.flatMap(space => space.map.toSeq.flatMap(section => mapChecksums(s"map/${space.id}", section))) ++
          save.spaces.filter(_.map.isDefined).map(space => s"undo/${space.id}" -> checksum(SpaceSection(undo = space.undo))) ++
          save.spaces.flatMap(space => space.movement.map(section => s"movement/${space.id}" -> checksum(section))) ++
          save.entityTypes.map(entityType => s"entity-type/${entityType.name}" -> checksum(entityType))
      )
    )
  }

  private def mapChecksums(key: String, map: MapSection): Seq[(String, Long)] =
    Seq(
      key -> checksum(map.copy(heights = Seq.empty, layers = Seq.empty)),
      s"$key/${LayerRegistry.Height}" -> checksum(MapSection(heights = map.heights))
    ) ++ map.layers.map(layer => s"$key/${layer.name}" -> checksum(layer))

  private def checksum(section: GeneratedMessage): Long = {
    val algorithm = CRC32C()
    algorithm.update(section.toByteArray)
    algorithm.getValue
  }
}
