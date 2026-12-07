package io.github.sndnv.owe.api.map

enum Distance {
  case Chebyshev, Manhattan, SquaredEuclidean

  def between(a: TileCoordinate, b: TileCoordinate): Int = {
    val dx = Math.abs(a.x - b.x)
    val dy = Math.abs(a.y - b.y)
    this match {
      case Chebyshev        => Math.max(dx, dy)
      case Manhattan        => dx + dy
      case SquaredEuclidean => dx * dx + dy * dy
    }
  }
}
