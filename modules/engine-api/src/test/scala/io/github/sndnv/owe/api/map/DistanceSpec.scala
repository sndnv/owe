package io.github.sndnv.owe.api.map

import io.github.sndnv.owe.api.map.Distance.Chebyshev
import io.github.sndnv.owe.api.map.Distance.Manhattan
import io.github.sndnv.owe.api.map.Distance.SquaredEuclidean
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.annotation.tailrec

class DistanceSpec extends AnyFlatSpec with Matchers {
  private val area = 6

  private val tiles = for (y <- 0 until area; x <- 0 until area) yield TileCoordinate(x = x, y = y)

  private val straightMoves = Seq((1, 0), (-1, 0), (0, 1), (0, -1))
  private val diagonalMoves = Seq((1, 1), (1, -1), (-1, 1), (-1, -1))

  private def steps(from: TileCoordinate, moves: Seq[(Int, Int)]): Map[TileCoordinate, Int] = {
    @tailrec
    def expand(frontier: Seq[TileCoordinate], reached: Map[TileCoordinate, Int], distance: Int): Map[TileCoordinate, Int] = {
      val next = frontier
        .flatMap(tile => moves.map((dx, dy) => (tile.x + dx, tile.y + dy)))
        .collect { case (x, y) if x >= 0 && x < area && y >= 0 && y < area => TileCoordinate(x = x, y = y) }
        .distinct
        .filterNot(reached.contains)

      if (next.isEmpty) reached
      else expand(frontier = next, reached = reached ++ next.map(_ -> (distance + 1)), distance = distance + 1)
    }

    expand(frontier = Seq(from), reached = Map(from -> 0), distance = 0)
  }

  "A Distance" should "measure Chebyshev distances as the number of straight or diagonal steps" in {
    tiles.foreach { a =>
      val reached = steps(a, straightMoves ++ diagonalMoves)
      tiles.foreach(b => Chebyshev.between(a, b) shouldBe reached(b))
    }
  }

  it should "measure Manhattan distances as the number of straight steps" in {
    tiles.foreach { a =>
      val reached = steps(a, straightMoves)
      tiles.foreach(b => Manhattan.between(a, b) shouldBe reached(b))
    }
  }

  it should "measure squared Euclidean distances" in {
    SquaredEuclidean.between(TileCoordinate(x = 1, y = 2), TileCoordinate(x = 4, y = 6)) shouldBe 25
    SquaredEuclidean.between(TileCoordinate(x = 4, y = 6), TileCoordinate(x = 1, y = 2)) shouldBe 25
    SquaredEuclidean.between(TileCoordinate(x = 3, y = 3), TileCoordinate(x = 3, y = 3)) shouldBe 0

    for (a <- tiles; b <- tiles) {
      SquaredEuclidean.between(a, b) shouldBe (a.x - b.x) * (a.x - b.x) + (a.y - b.y) * (a.y - b.y)
    }
  }

  it should "not overflow across the largest map" in {
    val first = TileCoordinate(x = 0, y = 0)
    val last = TileCoordinate(x = 4095, y = 4095)

    Chebyshev.between(first, last) shouldBe 4095
    Manhattan.between(first, last) shouldBe 8190
    SquaredEuclidean.between(first, last) shouldBe 33538050
  }
}
