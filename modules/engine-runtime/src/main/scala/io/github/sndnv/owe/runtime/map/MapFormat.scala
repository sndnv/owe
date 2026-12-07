package io.github.sndnv.owe.runtime.map

import io.github.sndnv.owe.api.core.FactionId
import io.github.sndnv.owe.api.core.SpaceId
import io.github.sndnv.owe.api.map.MapSize
import io.github.sndnv.owe.api.map.Orientation
import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.api.module.ModuleId
import io.github.sndnv.owe.protocol.map.MapFile
import io.github.sndnv.owe.protocol.map.MapHeader
import io.github.sndnv.owe.protocol.map.SpaceMapSection
import io.github.sndnv.owe.protocol.map.StructureRecord
import io.github.sndnv.owe.runtime.save.ColumnSections
import io.github.sndnv.owe.simulation.map.MapContent

import scala.collection.immutable.SortedMap

object MapFormat {
  val Version: Int = 2

  def write(module: ModuleId, maps: SortedMap[SpaceId, MapContent]): Array[Byte] =
    MapFile(
      header = Some(MapHeader(format = Version, module = module.value)),
      spaces = maps.toSeq.map { (space, content) =>
        SpaceMapSection(
          space = space.value,
          width = content.size.width,
          height = content.size.height,
          heights = content.heights,
          layers = content.layers.map(ColumnSections.toSection),
          structures = content.structures.map { structure =>
            StructureRecord(
              `type` = structure.entityType,
              x = structure.origin.x,
              y = structure.origin.y,
              orientation = structure.orientation.ordinal,
              variant = structure.variant,
              faction = structure.faction.value
            )
          }
        )
      }
    ).toByteArray

  def read(bytes: Array[Byte], module: ModuleId): SortedMap[SpaceId, MapContent] = {
    val file = MapFile.parseFrom(bytes)
    require(file.header.isDefined, "The map has no header")
    val header = file.getHeader
    require(
      header.format >= 1 && header.format <= Version,
      s"The map has format [${header.format}] but this engine reads formats [1, $Version]"
    )
    require(header.module == module.value, s"The map belongs to module [${header.module}], not [${module.value}]")
    val spaces = file.spaces.map(section => SpaceId(section.space))
    require(spaces == spaces.sorted.distinct, "The spaces of a map must be in increasing order without duplicates")
    SortedMap.from(spaces.zip(file.spaces).map { (space, section) =>
      space -> MapContent(
        size = MapSize(width = section.width, height = section.height),
        heights = section.heights.toVector,
        layers = section.layers.toVector.map(ColumnSections.toState),
        structures = section.structures.toVector.map { structure =>
          MapContent.Structure(
            entityType = structure.`type`,
            origin = TileCoordinate(x = structure.x, y = structure.y),
            orientation = Orientation.fromValue(structure.orientation),
            variant = structure.variant,
            faction = FactionId(structure.faction)
          )
        }
      )
    })
  }
}
