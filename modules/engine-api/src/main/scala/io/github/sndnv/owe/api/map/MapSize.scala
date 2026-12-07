package io.github.sndnv.owe.api.map

final case class MapSize(width: Int, height: Int) {
  require(width > 0 && width <= MapSize.MaxDimension, s"Map width must be in [1, ${MapSize.MaxDimension}] but [$width] provided")
  require(
    height > 0 && height <= MapSize.MaxDimension,
    s"Map height must be in [1, ${MapSize.MaxDimension}] but [$height] provided"
  )

  val chunkColumns: Int = (width + MapSize.ChunkSize - 1) / MapSize.ChunkSize
  val chunkRows: Int = (height + MapSize.ChunkSize - 1) / MapSize.ChunkSize
  val chunkCount: Int = chunkColumns * chunkRows

  def bounds: TileRectangle = TileRectangle(origin = TileCoordinate(x = 0, y = 0), width = width, height = height)

  def chunkIndex(coordinate: TileCoordinate): Int = {
    require(
      coordinate.x < width && coordinate.y < height,
      s"Tile [${coordinate.x}, ${coordinate.y}] is outside of map [$width x $height]"
    )
    (coordinate.y / MapSize.ChunkSize) * chunkColumns + coordinate.x / MapSize.ChunkSize
  }

  def chunkBounds(chunk: Int): TileRectangle = {
    require(chunk >= 0 && chunk < chunkCount, s"Chunk must be in [0, $chunkCount) but [$chunk] provided")
    val x = (chunk % chunkColumns) * MapSize.ChunkSize
    val y = (chunk / chunkColumns) * MapSize.ChunkSize
    TileRectangle(
      origin = TileCoordinate(x = x, y = y),
      width = Math.min(MapSize.ChunkSize, width - x),
      height = Math.min(MapSize.ChunkSize, height - y)
    )
  }
}

object MapSize {
  val MaxDimension: Int = 4096
  val ChunkSize: Int = 16
}
