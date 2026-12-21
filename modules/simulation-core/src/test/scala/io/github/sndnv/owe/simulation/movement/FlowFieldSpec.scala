package io.github.sndnv.owe.simulation.movement

import io.github.sndnv.owe.api.map.MapSize
import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.simulation.map.MapContent
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.annotation.tailrec
import scala.util.Random

class FlowFieldSpec extends AnyFlatSpec with Matchers {
  import FlowFieldSpec.expected
  import FlowFieldSpec.fieldOf
  import FlowFieldSpec.walk
  import GridSearchSpec.Boat
  import GridSearchSpec.Carter
  import GridSearchSpec.Fixture
  import GridSearchSpec.OnLand
  import GridSearchSpec.OnWater
  import GridSearchSpec.Walker
  import GridSearchSpec.tile

  "A FlowField" should "lead every tile toward its goal through chunk entrances, choosing ties clockwise from north" in {
    val fixture = Fixture(MapSize(width = 32, height = 16))
    val field = fieldOf(fixture = fixture, layer = OnLand, profile = Walker, goal = tile(29, 8))
    val steps = walk(field = field, from = tile(2, 8))

    field.next(tile(2, 8)) shouldBe FlowField.Next.Toward(tile(3, 8))
    field.next(tile(29, 8)) shouldBe FlowField.Next.Arrived
    steps.last shouldBe tile(29, 8)
    steps.containsSlice(Vector(tile(15, 15), tile(16, 15))) shouldBe true
    fixture.priceOf(profile = Walker, steps = steps.map(at => GridSearchSpec.land(at.x, at.y))) shouldBe Some(8396L)
  }

  it should "search only as far as asked and rebuild the tiles of a chunk only for values beyond what it searched" in {
    val fixture = Fixture(MapSize(width = 32, height = 16))
    val field = fieldOf(fixture = fixture, layer = OnLand, profile = Walker, goal = tile(29, 8))

    field.next(tile(20, 8)) shouldBe FlowField.Next.Toward(tile(21, 8))
    field.chunks shouldBe Vector(1 -> 2304L)
    field.reached shouldBe 1
    field.next(tile(2, 8)) shouldBe FlowField.Next.Toward(tile(3, 8))
    field.chunks shouldBe Vector(0 -> 8396L, 1 -> 2304L)
    field.reached shouldBe 5
    field.next(tile(20, 8)) shouldBe FlowField.Next.Toward(tile(21, 8))
    field.next(tile(21, 8)) shouldBe FlowField.Next.Toward(tile(22, 8))
    field.chunks shouldBe Vector(0 -> 8396L, 1 -> 2304L)
    field.next(tile(16, 15)) shouldBe FlowField.Next.Toward(tile(17, 14))
    field.chunks shouldBe Vector(0 -> 8396L, 1 -> 8396L)
    field.reached shouldBe 5
    Vector(0, 1, 2).map(field.dependsOn) shouldBe Vector(true, true, false)
  }

  it should "compute each tile's direction once while the area of its chunk lives" in {
    val fixture = Fixture(MapSize(width = 32, height = 16))
    val field = fieldOf(fixture = fixture, layer = OnLand, profile = Walker, goal = tile(29, 8))

    field.computed shouldBe 0
    field.next(tile(20, 8)) shouldBe FlowField.Next.Toward(tile(21, 8))
    field.next(tile(20, 8)) shouldBe FlowField.Next.Toward(tile(21, 8))
    field.next(tile(29, 8)) shouldBe FlowField.Next.Arrived
    field.computed shouldBe 1
    field.next(tile(2, 8)) shouldBe FlowField.Next.Toward(tile(3, 8))
    field.next(tile(20, 8)) shouldBe FlowField.Next.Toward(tile(21, 8))
    field.computed shouldBe 2
    field.next(tile(16, 15)) shouldBe FlowField.Next.Toward(tile(17, 14))
    field.chunks shouldBe Vector(0 -> 8396L, 1 -> 8396L)
    field.next(tile(20, 8)) shouldBe FlowField.Next.Toward(tile(21, 8))
    field.next(tile(2, 8)) shouldBe FlowField.Next.Toward(tile(3, 8))
    field.computed shouldBe 4
  }

  it should "answer lookups from tiles that cannot reach the goal without exploring the rest of the map" in {
    val fixture = Fixture(MapSize(width = 64, height = 32))
    def enclose(left: Int, top: Int, right: Int, bottom: Int): Unit =
      for {
        y <- top to bottom
        x <- left to right
        if x == left || x == right || y == top || y == bottom
      } fixture.paint(layer = OnLand, at = tile(x, y), value = 3)
    enclose(left = 2, top = 2, right = 6, bottom = 6)
    enclose(left = 12, top = 18, right = 20, bottom = 24)
    val field = fieldOf(fixture = fixture, layer = OnLand, profile = Walker, goal = tile(60, 16))

    field.next(tile(4, 4)) shouldBe FlowField.Next.Unreachable
    field.reached shouldBe 0
    (0 until 8).map(field.dependsOn) shouldBe Vector(true, true, false, false, true, false, false, false)
    field.next(tile(14, 21)) shouldBe FlowField.Next.Unreachable
    field.reached shouldBe 2
    field.next(tile(18, 20)) shouldBe FlowField.Next.Unreachable
    field.next(tile(40, 16)) shouldBe FlowField.Next.Toward(tile(41, 16))
    val explored = field.reached
    field.next(tile(4, 4)) shouldBe FlowField.Next.Unreachable
    field.next(tile(14, 21)) shouldBe FlowField.Next.Unreachable
    field.next(tile(18, 20)) shouldBe FlowField.Next.Unreachable
    field.reached shouldBe explored
    field.next(tile(10, 30)) shouldBe FlowField.Next.Toward(tile(11, 29))
    walk(field = field, from = tile(10, 30)).last shouldBe tile(60, 16)
  }

  it should "find nothing for enclosed goals, unenterable goals and goals across other layers" in {
    val enclosed = Fixture(MapSize(width = 16, height = 16))
    for {
      y <- 7 to 9
      x <- 7 to 9
      if x != 8 || y != 8
    } enclosed.paint(layer = OnLand, at = tile(x, y), value = 3)
    enclosed.paint(layer = OnLand, at = tile(2, 12), value = 3)
    val inside = fieldOf(fixture = enclosed, layer = OnLand, profile = Walker, goal = tile(8, 8))
    val outside = fieldOf(fixture = enclosed, layer = OnLand, profile = Walker, goal = tile(2, 2))
    val blocked = fieldOf(fixture = enclosed, layer = OnLand, profile = Walker, goal = tile(2, 12))
    val river = Fixture(MapSize(width = 32, height = 16))
    (0 until 16).foreach { y =>
      (10 to 12).foreach { x =>
        river.paint(layer = OnLand, at = tile(x, y), value = 0)
        river.paint(layer = OnWater, at = tile(x, y), value = 1)
      }
    }
    river.build(at = tile(9, 8), kind = 'j')
    river.build(at = tile(13, 8), kind = 'j')
    val across = fieldOf(fixture = river, layer = OnLand, profile = Walker, goal = tile(20, 8))

    inside.next(tile(2, 2)) shouldBe FlowField.Next.Unreachable
    inside.next(tile(8, 8)) shouldBe FlowField.Next.Arrived
    outside.next(tile(8, 8)) shouldBe FlowField.Next.Unreachable
    outside.next(tile(3, 2)) shouldBe FlowField.Next.Toward(tile(2, 2))
    blocked.next(tile(2, 12)) shouldBe FlowField.Next.Arrived
    blocked.next(tile(3, 12)) shouldBe FlowField.Next.Unreachable
    across.next(tile(2, 8)) shouldBe FlowField.Next.Unreachable
    across.next(tile(14, 8)) shouldBe FlowField.Next.Toward(tile(15, 9))
    river.find(
      profile = Walker,
      from = GridSearchSpec.land(2, 8),
      targets = GridSearchSpec.to(GridSearchSpec.land(20, 8))
    ) match {
      case PathSearch.Result.Found(_, steps, _, _) => steps.map(_.layer).distinct shouldBe Vector(OnLand, OnWater)
      case other                                   => fail(s"Unexpected result [$other]")
    }
  }

  it should "match a brute-force search through chunk entrances at every tile of random maps, whatever the order of queries" in {
    val fixture = Fixture(MapSize(width = 40, height = 24))
    val mapSize = fixture.mapSize
    val random = Random(23L)
    val landValues = Vector(0, 1, 1, 1, 1, 1, 2, 3, 4)
    val waterValues = Vector(0, 0, 1, 1, 2)
    val kinds = "jjpps.."
    var reached = 0
    var unreached = 0
    var walked = 0

    (0 until 6).foreach { round =>
      def any(): TileCoordinate = tile(random.nextInt(mapSize.width), random.nextInt(mapSize.height))
      (0 until 30).foreach(_ => fixture.paint(layer = OnLand, at = any(), value = landValues(random.nextInt(landValues.size))))
      (0 until 25).foreach(_ => fixture.paint(layer = OnWater, at = any(), value = waterValues(random.nextInt(waterValues.size))))
      (0 until 8).foreach(_ => fixture.raise(at = any(), height = Vector(0, 0, 0, 1, 1, 2)(random.nextInt(6))))
      (0 until 8).foreach(_ => fixture.build(at = any(), kind = kinds(random.nextInt(kinds.length))))

      Vector((OnLand, Walker), (OnLand, Carter), (OnWater, Boat)).foreach { (layer, profile) =>
        val goal = any()
        val oracle = GridOracle(
          size = mapSize,
          classOf = fixture.tiles.classAt(layer, _),
          heightOf = fixture.tiles.heightAt,
          passageAt = fixture.tiles.hasPassage(layer, _),
          costs = fixture.registry.costs(profile)(layer)
        )
        val distances = oracle.distancesToward(goal)
        def distanceOf(at: TileCoordinate): Long = distances(at.y * mapSize.width + at.x)
        val tiles = MapContent.rowMajor(mapSize)
        val ordered = fieldOf(fixture = fixture, layer = layer, profile = profile, goal = goal)
        val shuffled = fieldOf(fixture = fixture, layer = layer, profile = profile, goal = goal)

        withClue(s"round [$round], layer [$layer], profile [$profile], goal [${goal.x}, ${goal.y}]: ") {
          (random.shuffle(tiles) ++ tiles.take(40)).foreach { at =>
            shuffled.next(at) shouldBe expected(oracle = oracle, distanceOf = distanceOf, goal = goal, at = at)
          }
          tiles.foreach { at =>
            val answer = expected(oracle = oracle, distanceOf = distanceOf, goal = goal, at = at)
            ordered.next(at) shouldBe answer
            answer match {
              case FlowField.Next.Unreachable => unreached += 1
              case _                          => reached += 1
            }
          }
          random.shuffle(tiles.filter(at => oracle.isEnterable(at) && distanceOf(at) != Long.MaxValue)).take(4).foreach { from =>
            val steps = walk(field = fieldOf(fixture = fixture, layer = layer, profile = profile, goal = goal), from = from)
            val costs =
              steps.zip(steps.tail).map((first, second) => oracle.movesFrom(first).find(_.to == second).map(_.cost.toLong))
            costs.forall(_.isDefined) shouldBe true
            costs.flatten.sum shouldBe distanceOf(from)
            walked += 1
          }
        }
      }
    }

    reached should be > 2000
    unreached should be > 500
    walked should be > 40
  }
}

object FlowFieldSpec {
  def fieldOf(fixture: GridSearchSpec.Fixture, layer: Int, profile: Int, goal: TileCoordinate): FlowField =
    FlowField(
      size = fixture.mapSize,
      grid = fixture.search.gridOf(layer),
      tiles = fixture.tiles,
      layer = layer,
      profile = profile,
      costs = fixture.registry.costs(profile)(layer),
      goal = goal
    )

  def expected(
    oracle: GridOracle,
    distanceOf: TileCoordinate => Long,
    goal: TileCoordinate,
    at: TileCoordinate
  ): FlowField.Next =
    if (at == goal) FlowField.Next.Arrived
    else if (!oracle.isEnterable(at))
      oracle
        .stepsFrom(at)
        .filter(step => distanceOf(step.to) != Long.MaxValue)
        .map(step => (step.cost + distanceOf(step.to), step.to))
        .minByOption(_._1)
        .fold(FlowField.Next.Unreachable)((_, next) => FlowField.Next.Toward(next))
    else if (distanceOf(at) == Long.MaxValue) FlowField.Next.Unreachable
    else {
      val (cost, next) = oracle
        .movesFrom(at)
        .filter(step => distanceOf(step.to) != Long.MaxValue)
        .map(step => (step.cost + distanceOf(step.to), step.to))
        .minBy(_._1)
      require(cost == distanceOf(at), s"Expected the cheapest move from [${at.x}, ${at.y}] to cost [${distanceOf(at)}]")
      FlowField.Next.Toward(next)
    }

  def walk(field: FlowField, from: TileCoordinate): Vector[TileCoordinate] = {
    @tailrec
    def continue(steps: Vector[TileCoordinate]): Vector[TileCoordinate] =
      field.next(steps.last) match {
        case FlowField.Next.Toward(next) if steps.size < 10000 => continue(steps :+ next)
        case FlowField.Next.Arrived                            => steps
        case other => throw IllegalStateException(s"Unexpected [$other] after [${steps.size}] steps from [${from.x}, ${from.y}]")
      }
    continue(Vector(from))
  }
}
