package io.github.sndnv.owe.simulation.map

import io.github.sndnv.owe.api.core.FactionId
import io.github.sndnv.owe.api.map.MapSize
import io.github.sndnv.owe.api.map.Orientation
import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.api.module.migration.ColumnState

final case class MapContent(
  size: MapSize,
  heights: Vector[Int],
  layers: Vector[ColumnState],
  structures: Vector[MapContent.Structure] = Vector.empty
)

object MapContent {
  final case class Structure(
    entityType: String,
    origin: TileCoordinate,
    orientation: Orientation,
    variant: Int,
    faction: FactionId
  )

  def flat(size: MapSize): MapContent =
    generate(size)(_ => 0)

  def generate(size: MapSize)(height: TileCoordinate => Int): MapContent =
    MapContent(size = size, heights = rowMajor(size).map(height), layers = Vector.empty)

  def rowMajor(size: MapSize): Vector[TileCoordinate] =
    (for (y <- 0 until size.height; x <- 0 until size.width) yield TileCoordinate(x = x, y = y)).toVector
}
