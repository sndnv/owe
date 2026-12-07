package io.github.sndnv.owe.api.map

enum Orientation(val quarterTurns: Int, val mirrored: Boolean) {
  case Rotated0 extends Orientation(quarterTurns = 0, mirrored = false)
  case Rotated90 extends Orientation(quarterTurns = 1, mirrored = false)
  case Rotated180 extends Orientation(quarterTurns = 2, mirrored = false)
  case Rotated270 extends Orientation(quarterTurns = 3, mirrored = false)
  case Mirrored0 extends Orientation(quarterTurns = 0, mirrored = true)
  case Mirrored90 extends Orientation(quarterTurns = 1, mirrored = true)
  case Mirrored180 extends Orientation(quarterTurns = 2, mirrored = true)
  case Mirrored270 extends Orientation(quarterTurns = 3, mirrored = true)

  def swapsAxes: Boolean = quarterTurns % 2 == 1

  def transform(offset: TileOffset, width: Int, height: Int): TileOffset = {
    val dx = if (mirrored) width - 1 - offset.dx else offset.dx
    quarterTurns match {
      case 0 => TileOffset(dx = dx, dy = offset.dy)
      case 1 => TileOffset(dx = height - 1 - offset.dy, dy = dx)
      case 2 => TileOffset(dx = width - 1 - dx, dy = height - 1 - offset.dy)
      case _ => TileOffset(dx = offset.dy, dy = width - 1 - dx)
    }
  }
}

object Orientation {
  def fromValue(value: Int): Orientation = {
    require(value >= 0 && value < values.length, s"Orientation must be in [0, ${values.length}) but [$value] provided")
    fromOrdinal(value)
  }
}
