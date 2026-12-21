package io.github.sndnv.owe.simulation.map

import io.github.sndnv.owe.api.input.Routing
import io.github.sndnv.owe.api.map.MapSize
import io.github.sndnv.owe.api.map.TileCoordinate
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.util.Random

class RoutesSpec extends AnyFlatSpec with Matchers {
  import RoutesSpec.Oracle
  import RoutesSpec.mapSize
  import RoutesSpec.tiles

  "Routes" should "follow straight lines along the axis with the larger distance" in {
    straight((2, 3), (5, 3)) shouldBe tiles((2, 3), (3, 3), (4, 3), (5, 3))
    straight((5, 3), (2, 3)) shouldBe tiles((5, 3), (4, 3), (3, 3), (2, 3))
    straight((2, 3), (2, 1)) shouldBe tiles((2, 3), (2, 2), (2, 1))
    straight((2, 1), (2, 3)) shouldBe tiles((2, 1), (2, 2), (2, 3))
    straight((2, 3), (5, 4)) shouldBe tiles((2, 3), (3, 3), (4, 3), (5, 3))
    straight((2, 3), (3, 7)) shouldBe tiles((2, 3), (2, 4), (2, 5), (2, 6), (2, 7))
    straight((2, 3), (4, 5)) shouldBe tiles((2, 3), (3, 3), (4, 3))
    straight((2, 3), (2, 3)) shouldBe tiles((2, 3))
    straight((9, 3), (14, 3)) shouldBe tiles((9, 3), (10, 3), (11, 3))
  }

  they should "follow L-shaped lines horizontally first" in {
    lShaped((2, 2), (4, 5)) shouldBe tiles((2, 2), (3, 2), (4, 2), (4, 3), (4, 4), (4, 5))
    lShaped((4, 5), (2, 2)) shouldBe tiles((4, 5), (3, 5), (2, 5), (2, 4), (2, 3), (2, 2))
    lShaped((2, 5), (4, 2)) shouldBe tiles((2, 5), (3, 5), (4, 5), (4, 4), (4, 3), (4, 2))
    lShaped((4, 2), (2, 5)) shouldBe tiles((4, 2), (3, 2), (2, 2), (2, 3), (2, 4), (2, 5))
    lShaped((2, 2), (2, 4)) shouldBe tiles((2, 2), (2, 3), (2, 4))
    lShaped((2, 2), (4, 2)) shouldBe tiles((2, 2), (3, 2), (4, 2))
    lShaped((2, 2), (2, 2)) shouldBe tiles((2, 2))
    lShaped((10, 8), (13, 12)) shouldBe tiles((10, 8), (11, 8))
  }

  they should "find the L-shaped line on open maps and detour around blocked tiles otherwise" in {
    val ends = Vector((2, 2) -> (4, 5), (4, 5) -> (2, 2), (2, 5) -> (4, 2), (4, 2) -> (2, 5), (2, 2) -> (2, 4), (3, 3) -> (3, 3))
    ends.foreach((from, to) => pathfind(from, to)(_ => true) shouldBe Some(lShaped(from, to)))

    val wall = tiles((4, 0), (4, 1), (4, 2), (4, 3))
    pathfind((2, 1), (6, 1))(tile => !wall.contains(tile)) shouldBe Some(
      tiles((2, 1), (3, 1), (3, 2), (3, 3), (3, 4), (4, 4), (5, 4), (6, 4), (6, 3), (6, 2), (6, 1))
    )
    val fence = (0 until mapSize.height).map(y => (5, y)).filter(_ != (5, 7)).map((x, y) => TileCoordinate(x = x, y = y))
    pathfind((2, 2), (8, 2))(tile => !fence.contains(tile)) shouldBe Some(
      tiles((2, 2), (3, 2), (4, 2), (4, 3), (4, 4), (4, 5), (4, 6), (4, 7), (5, 7), (6, 7), (7, 7), (8, 7)) ++
        tiles((8, 6), (8, 5), (8, 4), (8, 3), (8, 2))
    )
  }

  they should "find no route between ends that are blocked, off the map or not connected" in {
    val fence = (0 until mapSize.height).map(y => TileCoordinate(x = 5, y = y))
    pathfind((2, 2), (8, 2))(tile => !fence.contains(tile)) shouldBe None
    pathfind((2, 2), (8, 2))(_ != TileCoordinate(x = 8, y = 2)) shouldBe None
    pathfind((2, 2), (8, 2))(_ != TileCoordinate(x = 2, y = 2)) shouldBe None
    pathfind((2, 2), (2, 2))(_ != TileCoordinate(x = 2, y = 2)) shouldBe None
    pathfind((2, 2), (mapSize.width, 2))(_ => true) shouldBe None
    pathfind((2, 2), (2, mapSize.height))(_ => true) shouldBe None
    pathfind((mapSize.width, 2), (2, 2))(_ => true) shouldBe None
  }

  they should "find shortest routes that take the first of east, west, north and south that gets closer" in {
    val random = Random(5L)
    val chunked = MapSize(width = 40, height = 36)
    randomRoutes(random = random, size = mapSize, rounds = 300).size should be > 100
    val routes = randomRoutes(random = random, size = chunked, rounds = 200)
    routes.count(_.map(chunked.chunkIndex).distinct.size > 2) should be > 30
    routes.count(_.exists(tile => tile.x >= 32 || tile.y >= 32)) should be > 30
  }

  private def randomRoutes(random: Random, size: MapSize, rounds: Int): Vector[Vector[TileCoordinate]] =
    (0 until rounds).toVector.flatMap { round =>
      val blocked = Vector.fill(size.width * size.height)(random.nextInt(100) < 30)
      def passable(tile: TileCoordinate): Boolean = !blocked(tile.y * size.width + tile.x)
      val from = TileCoordinate(x = random.nextInt(size.width), y = random.nextInt(size.height))
      val to = TileCoordinate(x = random.nextInt(size.width), y = random.nextInt(size.height))
      val oracle = Oracle(size = size, passable = passable, to = to)
      val found = Routes.line(from = from, to = to, routing = Routing.Pathfind, size = size)(passable)

      withClue(s"[${size.width} x ${size.height}] round [$round] from [${from.x}, ${from.y}] to [${to.x}, ${to.y}]: ") {
        found.map(_.size) shouldBe oracle.distance(from).map(_ + 1)
        found.foreach { route =>
          (route.head, route.last) shouldBe (from, to)
          route.forall(passable) shouldBe true
          route.lazyZip(route.tail).foreach { (tile, next) =>
            Some(next) shouldBe RoutesSpec.Order
              .map(step => (tile.x + step._1, tile.y + step._2))
              .filter((x, y) => x >= 0 && x < size.width && y >= 0 && y < size.height)
              .map((x, y) => TileCoordinate(x = x, y = y))
              .find(candidate => oracle.distance(candidate) == oracle.distance(tile).map(_ - 1))
          }
        }
        Routes.line(from = from, to = to, routing = Routing.Pathfind, size = size)(passable) shouldBe found
      }
      found
    }

  private def straight(from: (Int, Int), to: (Int, Int)): Vector[TileCoordinate] =
    line(from = from, to = to, routing = Routing.Straight)

  private def lShaped(from: (Int, Int), to: (Int, Int)): Vector[TileCoordinate] =
    line(from = from, to = to, routing = Routing.LShape)

  private def line(from: (Int, Int), to: (Int, Int), routing: Routing): Vector[TileCoordinate] =
    Routes
      .line(
        from = TileCoordinate(x = from._1, y = from._2),
        to = TileCoordinate(x = to._1, y = to._2),
        routing = routing,
        size = mapSize
      )(_ => fail("Lines do not check tiles"))
      .getOrElse(fail("No line"))

  private def pathfind(from: (Int, Int), to: (Int, Int))(passable: TileCoordinate => Boolean): Option[Vector[TileCoordinate]] =
    Routes.line(
      from = TileCoordinate(x = from._1, y = from._2),
      to = TileCoordinate(x = to._1, y = to._2),
      routing = Routing.Pathfind,
      size = mapSize
    )(passable)
}

object RoutesSpec {
  val mapSize: MapSize = MapSize(width = 12, height = 10)

  val Order: Vector[(Int, Int)] = Vector((1, 0), (-1, 0), (0, -1), (0, 1))

  def tiles(positions: (Int, Int)*): Vector[TileCoordinate] =
    positions.toVector.map((x, y) => TileCoordinate(x = x, y = y))

  final class Oracle(size: MapSize, passable: TileCoordinate => Boolean, to: TileCoordinate) {
    private val all: Vector[TileCoordinate] =
      (0 until size.height).toVector.flatMap(y => (0 until size.width).map(x => TileCoordinate(x = x, y = y)))

    private val distances: Map[TileCoordinate, Int] = {
      var known = if (passable(to)) Map(to -> 0) else Map.empty[TileCoordinate, Int]
      var changed = true
      while (changed) {
        val next = all.filter(passable).foldLeft(known) { (current, tile) =>
          Order
            .map((dx, dy) => (tile.x + dx, tile.y + dy))
            .collect {
              case (x, y) if x >= 0 && x < size.width && y >= 0 && y < size.height => TileCoordinate(x = x, y = y)
            }
            .flatMap(current.get)
            .minOption
            .filter(best => current.get(tile).forall(_ > best + 1))
            .fold(current)(best => current.updated(tile, best + 1))
        }
        changed = next != known
        known = next
      }
      known
    }

    def distance(tile: TileCoordinate): Option[Int] =
      distances.get(tile)
  }
}
