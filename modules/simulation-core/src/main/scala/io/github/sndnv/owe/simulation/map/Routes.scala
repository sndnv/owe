package io.github.sndnv.owe.simulation.map

import io.github.sndnv.owe.api.input.Routing
import io.github.sndnv.owe.api.map.TileCoordinate

object Routes {
  def line(from: TileCoordinate, to: TileCoordinate, routing: Routing): Vector[TileCoordinate] = {
    val horizontal = span(from.x, to.x).map(x => TileCoordinate(x = x, y = from.y))
    routing match {
      case Routing.Straight =>
        if (Math.abs(to.x - from.x) >= Math.abs(to.y - from.y)) horizontal
        else span(from.y, to.y).map(y => TileCoordinate(x = from.x, y = y))
      case Routing.LShape =>
        horizontal ++ span(from.y, to.y).drop(1).map(y => TileCoordinate(x = to.x, y = y))
    }
  }

  private def span(from: Int, to: Int): Vector[Int] =
    (0 to Math.abs(to - from)).toVector.map(step => from + step * Integer.signum(to - from))
}
