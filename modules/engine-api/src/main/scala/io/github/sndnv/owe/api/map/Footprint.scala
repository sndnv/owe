package io.github.sndnv.owe.api.map

import scala.collection.immutable.BitSet

final case class Footprint(width: Int, height: Int, tiles: BitSet) {
  require(
    width > 0 && width <= MapSize.MaxDimension,
    s"Footprint width must be in [1, ${MapSize.MaxDimension}] but [$width] provided"
  )
  require(
    height > 0 && height <= MapSize.MaxDimension,
    s"Footprint height must be in [1, ${MapSize.MaxDimension}] but [$height] provided"
  )
  require(
    tiles.forall(_ < width * height),
    s"Footprint tiles must be in [0, ${width * height}) but [${tiles.mkString(", ")}] provided"
  )
  require(
    tiles.exists(_ / width == 0) && tiles.exists(_ / width == height - 1) &&
      tiles.exists(_ % width == 0) && tiles.exists(_ % width == width - 1),
    s"Footprint tiles must fill the first and last row and column of [$width x $height] but [${tiles.mkString(", ")}] provided"
  )

  lazy val offsets: Vector[TileOffset] =
    tiles.toVector.map(tile => TileOffset(dx = tile % width, dy = tile / width))

  def contains(offset: TileOffset): Boolean =
    offset.dx >= 0 && offset.dx < width && offset.dy >= 0 && offset.dy < height && tiles.contains(offset.dy * width + offset.dx)

  def oriented(orientation: Orientation): Footprint = {
    val (orientedWidth, orientedHeight) = if (orientation.swapsAxes) (height, width) else (width, height)
    Footprint(
      width = orientedWidth,
      height = orientedHeight,
      tiles = offsets
        .map { offset =>
          val transformed = orientation.transform(offset = offset, width = width, height = height)
          transformed.dy * orientedWidth + transformed.dx
        }
        .to(BitSet)
    )
  }
}

object Footprint {
  def rectangle(width: Int, height: Int): Footprint =
    Footprint(width = width, height = height, tiles = (0 until width * height).to(BitSet))
}
