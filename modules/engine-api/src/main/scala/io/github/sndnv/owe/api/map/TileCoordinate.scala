package io.github.sndnv.owe.api.map

opaque type TileCoordinate = Int

object TileCoordinate {
  private val AxisBits: Int = 16
  private val AxisMask: Int = 0xffff
  private val MortonXBits: Int = 0x55555555
  private val MortonYBits: Int = 0xaaaaaaaa

  def apply(x: Int, y: Int): TileCoordinate = {
    require(x >= 0 && x < MapSize.MaxDimension, s"Tile x must be in [0, ${MapSize.MaxDimension}) but [$x] provided")
    require(y >= 0 && y < MapSize.MaxDimension, s"Tile y must be in [0, ${MapSize.MaxDimension}) but [$y] provided")
    (y << AxisBits) | x
  }

  def fromValue(value: Int): TileCoordinate =
    TileCoordinate(x = value & AxisMask, y = value >> AxisBits)

  def fromMorton(code: Int): TileCoordinate =
    TileCoordinate(x = Integer.compress(code, MortonXBits), y = Integer.compress(code, MortonYBits))

  extension (coordinate: TileCoordinate) {
    def x: Int = coordinate & AxisMask
    def y: Int = coordinate >>> AxisBits
    def value: Int = coordinate
    def morton: Int = Integer.expand(x, MortonXBits) | Integer.expand(y, MortonYBits)
    def indexInChunk: Int = (y % MapSize.ChunkSize) * MapSize.ChunkSize + x % MapSize.ChunkSize
  }

  given Ordering[TileCoordinate] = Ordering.Int
}
