package io.github.sndnv.owe.game.testbed.transit

import io.github.sndnv.owe.api.map.MapSize
import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.api.map.TileRectangle

object TransitArea {
  def around(size: MapSize, tile: TileCoordinate, reach: Int): TileRectangle = {
    val x = Math.max(0, tile.x - reach)
    val y = Math.max(0, tile.y - reach)
    TileRectangle(
      origin = TileCoordinate(x = x, y = y),
      width = Math.min(size.width, tile.x + reach + 1) - x,
      height = Math.min(size.height, tile.y + reach + 1) - y
    )
  }
}
