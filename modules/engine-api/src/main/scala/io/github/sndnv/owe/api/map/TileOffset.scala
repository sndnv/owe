package io.github.sndnv.owe.api.map

final case class TileOffset(dx: Int, dy: Int) {
  require(
    dx > -MapSize.MaxDimension && dx < MapSize.MaxDimension,
    s"Tile offset dx must be in (-${MapSize.MaxDimension}, ${MapSize.MaxDimension}) but [$dx] provided"
  )
  require(
    dy > -MapSize.MaxDimension && dy < MapSize.MaxDimension,
    s"Tile offset dy must be in (-${MapSize.MaxDimension}, ${MapSize.MaxDimension}) but [$dy] provided"
  )
}
