package io.github.sndnv.owe.api.map

final case class TileRectangle(origin: TileCoordinate, width: Int, height: Int) {
  require(
    width > 0 && origin.x + width <= MapSize.MaxDimension,
    s"Tile rectangle width must be in [1, ${MapSize.MaxDimension - origin.x}] but [$width] provided"
  )
  require(
    height > 0 && origin.y + height <= MapSize.MaxDimension,
    s"Tile rectangle height must be in [1, ${MapSize.MaxDimension - origin.y}] but [$height] provided"
  )

  private def endX: Int = origin.x + width
  private def endY: Int = origin.y + height

  def contains(coordinate: TileCoordinate): Boolean =
    coordinate.x >= origin.x && coordinate.x < endX && coordinate.y >= origin.y && coordinate.y < endY

  def contains(rectangle: TileRectangle): Boolean =
    rectangle.origin.x >= origin.x && rectangle.endX <= endX && rectangle.origin.y >= origin.y && rectangle.endY <= endY

  def intersects(rectangle: TileRectangle): Boolean =
    rectangle.origin.x < endX && origin.x < rectangle.endX && rectangle.origin.y < endY && origin.y < rectangle.endY
}
