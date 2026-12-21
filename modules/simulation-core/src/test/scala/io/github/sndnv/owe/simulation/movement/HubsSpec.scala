package io.github.sndnv.owe.simulation.movement

import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.api.movement.Hub
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.mutable
import scala.util.Random

class HubsSpec extends AnyFlatSpec with Matchers {
  import HubTreeSpec.Cart
  import HubTreeSpec.Walker
  import HubTreeSpec.tile
  import HubsSpec.Fixture
  import HubsSpec.entity
  import HubsSpec.step
  import HubsSpec.to

  "Hubs" should "serve entity goals of hubs from their trees at one expansion per lookup" in {
    val fixture = Fixture()
    fixture.draw("rrrrrrr", "...r...", "...r...")
    fixture.attach(entity(1), tile(5, 0))
    fixture.hubs.declare(fixture.key(entity = entity(1), profile = Walker, direction = Hub.Direction.To))

    fixture.route(profile = Walker, from = tile(3, 2), targets = to(entity(1), tile(5, 0))) shouldBe PathSearch.Result.Found(
      target = Some(entity(1)),
      steps = Vector(tile(3, 2), tile(3, 1), tile(3, 0), tile(4, 0), tile(5, 0)).map(step),
      cost = 1024L,
      expanded = 1
    )
    fixture.route(profile = Walker, from = tile(5, 0), targets = to(entity(1), tile(5, 0))) shouldBe PathSearch.Result.Found(
      target = Some(entity(1)),
      steps = Vector(step(tile(5, 0))),
      cost = 0L,
      expanded = 1
    )
    fixture.route(profile = Walker, from = tile(3, 2), targets = to(entity(1), tile(5, 0)), maxCost = 1024L) match {
      case PathSearch.Result.Found(target, _, cost, expanded) => (target, cost, expanded) shouldBe (Some(entity(1)), 1024L, 1)
      case other                                              => fail(s"Unexpected result [$other]")
    }
    fixture.route(profile = Walker, from = tile(3, 2), targets = to(entity(1), tile(5, 0)), maxCost = 1023L) shouldBe
      PathSearch.Result.NotFound(expanded = 1)
    fixture.route(profile = Walker, from = tile(0, 1), targets = to(entity(1), tile(5, 0))) shouldBe
      PathSearch.Result.NotFound(expanded = 1)
    fixture.calls shouldBe Vector.empty

    fixture.route(profile = Cart, from = tile(3, 2), targets = to(entity(1), tile(5, 0))) shouldBe PathSearch.Result.Found(
      target = Some(entity(1)),
      steps = Vector(tile(3, 2), tile(3, 1), tile(3, 0), tile(4, 0), tile(5, 0)).map(step),
      cost = 1024L,
      expanded = 3
    )
    fixture.calls shouldBe Vector((to(entity(1), tile(5, 0)), Long.MaxValue))
    fixture.route(profile = Walker, from = tile(3, 2), targets = Vector.empty) shouldBe PathSearch.Result.NotFound(expanded = 0)
    fixture.calls.size shouldBe 1
  }

  it should "pick the best of hub and other candidates by cost, then by entity, within the maximum cost" in {
    val fixture = Fixture()
    fixture.draw("rrrrrrrrr")
    fixture.attach(entity(3), tile(0, 0))
    fixture.attach(entity(5), tile(2, 0))
    fixture.attach(entity(6), tile(8, 0))
    Vector(3, 5, 6).foreach(id =>
      fixture.hubs.declare(fixture.key(entity = entity(id), profile = Walker, direction = Hub.Direction.To))
    )
    val far = to(entity(3), tile(0, 0)) ++ to(entity(6), tile(8, 0))

    fixture.route(profile = Walker, from = tile(4, 0), targets = far ++ to(entity(4), tile(6, 0))) match {
      case PathSearch.Result.Found(target, steps, cost, expanded) =>
        (target, steps.last, cost, expanded) shouldBe (Some(entity(4)), step(tile(6, 0)), 512L, 2 + 2)
      case other => fail(s"Unexpected result [$other]")
    }
    fixture.calls.last shouldBe (to(entity(4), tile(6, 0)), 1024L)

    fixture.route(
      profile = Walker,
      from = tile(4, 0),
      targets = far ++ to(entity(4), tile(6, 0)) ++ to(entity(5), tile(2, 0))
    ) match {
      case PathSearch.Result.Found(target, steps, cost, expanded) =>
        (target, steps, cost, expanded) shouldBe (Some(entity(4)), Vector(4, 5, 6).map(x => step(tile(x, 0))), 512L, 3 + 2)
      case other => fail(s"Unexpected result [$other]")
    }
    fixture.calls.last shouldBe (to(entity(4), tile(6, 0)), 512L)
    fixture.route(
      profile = Walker,
      from = tile(4, 0),
      targets = far ++ to(entity(7), tile(6, 0)) ++ to(entity(5), tile(2, 0))
    ) match {
      case PathSearch.Result.Found(target, steps, cost, _) =>
        (target, steps, cost) shouldBe (Some(entity(5)), Vector(4, 3, 2).map(x => step(tile(x, 0))), 512L)
      case other => fail(s"Unexpected result [$other]")
    }
    fixture.route(profile = Walker, from = tile(4, 0), targets = far) match {
      case PathSearch.Result.Found(target, _, cost, expanded) => (target, cost, expanded) shouldBe (Some(entity(3)), 1024L, 2)
      case other                                              => fail(s"Unexpected result [$other]")
    }
    fixture.route(profile = Walker, from = tile(4, 0), targets = far ++ to(entity(4), tile(6, 0)), maxCost = 511L) shouldBe
      PathSearch.Result.NotFound(expanded = 2)
    fixture.calls.last shouldBe (to(entity(4), tile(6, 0)), 511L)
  }

  it should "serve every goal from the tree of a hub the walker leaves from" in {
    val fixture = Fixture()
    fixture.draw("rrrrrrr", "...r...", "...r...")
    fixture.attach(entity(7), tile(1, 0), tile(6, 0))
    fixture.attach(entity(2), tile(3, 2))
    fixture.hubs.declare(fixture.key(entity = entity(7), profile = Walker, direction = Hub.Direction.From))
    fixture.hubs.declare(fixture.key(entity = entity(2), profile = Walker, direction = Hub.Direction.To))

    fixture.route(
      profile = Walker,
      from = tile(1, 0),
      targets = Vector(PathSearch.Target(step = step(tile(3, 2)), entity = None))
    ) shouldBe
      PathSearch.Result.Found(
        target = None,
        steps = Vector(tile(1, 0), tile(2, 0), tile(3, 0), tile(3, 1), tile(3, 2)).map(step),
        cost = 1024L,
        expanded = 1
      )
    val elsewhere = PathSearch.Target(step = PathSearch.Step(layer = 1, tile = tile(2, 0)), entity = Some(entity(1)))
    fixture.route(
      profile = Walker,
      from = tile(6, 0),
      targets = Vector(elsewhere) ++ to(entity(4), tile(4, 0)) ++ to(entity(9), tile(0, 0))
    ) shouldBe
      PathSearch.Result.Found(
        target = Some(entity(4)),
        steps = Vector(6, 5, 4).map(x => step(tile(x, 0))),
        cost = 512L,
        expanded = 1
      )
    fixture.route(profile = Walker, from = tile(6, 0), targets = Vector(elsewhere)) shouldBe PathSearch.Result.NotFound(expanded =
      1
    )
    fixture.route(profile = Walker, from = tile(1, 0), targets = to(entity(2), tile(3, 2)) ++ to(entity(9), tile(0, 0))) shouldBe
      PathSearch.Result.Found(
        target = Some(entity(9)),
        steps = Vector(1, 0).map(x => step(tile(x, 0))),
        cost = 256L,
        expanded = 2
      )
    fixture.route(profile = Walker, from = tile(1, 0), targets = to(entity(2), tile(3, 2)) ++ to(entity(1), tile(5, 0))) shouldBe
      PathSearch.Result.Found(
        target = Some(entity(1)),
        steps = (1 to 5).toVector.map(x => step(tile(x, 0))),
        cost = 1024L,
        expanded = 2
      )
    fixture.calls shouldBe Vector.empty
    fixture.hubs.cached shouldBe Vector(
      (fixture.key(entity = entity(2), profile = Walker, direction = Hub.Direction.To), Hubs.AllRoots),
      (fixture.key(entity = entity(7), profile = Walker, direction = Hub.Direction.From), tile(1, 0).value),
      (fixture.key(entity = entity(7), profile = Walker, direction = Hub.Direction.From), tile(6, 0).value)
    )

    fixture.route(profile = Walker, from = tile(2, 0), targets = to(entity(9), tile(0, 0))) match {
      case PathSearch.Result.Found(_, _, cost, expanded) => (cost, expanded) shouldBe (512L, 2)
      case other                                         => fail(s"Unexpected result [$other]")
    }
    fixture.route(profile = Cart, from = tile(1, 0), targets = to(entity(9), tile(0, 0))) match {
      case PathSearch.Result.Found(_, _, cost, expanded) => (cost, expanded) shouldBe (256L, 2)
      case other                                         => fail(s"Unexpected result [$other]")
    }
    fixture.route(profile = Walker, from = tile(1, 0), targets = to(entity(2), tile(3, 2))) match {
      case PathSearch.Result.Found(target, _, cost, expanded) => (target, cost, expanded) shouldBe (Some(entity(2)), 1024L, 1)
      case other                                              => fail(s"Unexpected result [$other]")
    }
    fixture.calls.size shouldBe 2
  }

  it should "drop the trees of changed components, changed roots and removed hubs" in {
    val fixture = Fixture()
    fixture.draw("rrr.rrr")
    fixture.attach(entity(1), tile(0, 0))
    fixture.attach(entity(2), tile(6, 0))
    fixture.attach(entity(3), tile(4, 0))
    val first = fixture.key(entity = entity(1), profile = Walker, direction = Hub.Direction.To)
    val second = fixture.key(entity = entity(2), profile = Walker, direction = Hub.Direction.To)
    val third = fixture.key(entity = entity(3), profile = Walker, direction = Hub.Direction.From)
    Vector(third, second, first, first).foreach(fixture.hubs.declare)
    def costTo(id: Int, at: TileCoordinate, from: TileCoordinate): Long =
      fixture.route(profile = Walker, from = from, targets = to(entity(id), at)) match {
        case PathSearch.Result.Found(_, _, cost, _) => cost
        case other                                  => fail(s"Unexpected result [$other]")
      }

    fixture.hubs.state shouldBe Vector(first, second, third)
    costTo(id = 1, at = tile(0, 0), from = tile(2, 0)) shouldBe 512L
    costTo(id = 2, at = tile(6, 0), from = tile(4, 0)) shouldBe 512L
    fixture.route(profile = Walker, from = tile(4, 0), targets = to(entity(9), tile(5, 0))): Unit
    fixture.hubs.cached shouldBe Vector((first, Hubs.AllRoots), (second, Hubs.AllRoots), (third, tile(4, 0).value))

    fixture.paint(tile(1, 0), 'g')
    val change = fixture.graph.rebuild(Vector(tile(1, 0)))
    change.touched shouldBe Vector(tile(0, 0).value)
    fixture.hubs.invalidate(change.touched.map(1 -> _))
    fixture.hubs.cached.size shouldBe 3
    fixture.hubs.invalidate(change.touched.map(0 -> _))
    fixture.hubs.cached shouldBe Vector((second, Hubs.AllRoots), (third, tile(4, 0).value))
    costTo(id = 1, at = tile(0, 0), from = tile(2, 0)) shouldBe 1280L

    fixture.attach(entity(2), tile(5, 0))
    costTo(id = 2, at = tile(5, 0), from = tile(4, 0)) shouldBe 256L
    fixture.hubs.cached shouldBe Vector((first, Hubs.AllRoots), (second, Hubs.AllRoots), (third, tile(4, 0).value))

    fixture.hubs.remove(third)
    fixture.hubs.remove(third)
    fixture.hubs.state shouldBe Vector(first, second)
    fixture.hubs.cached shouldBe Vector((first, Hubs.AllRoots), (second, Hubs.AllRoots))
    fixture.hubs.removeEntity(entity(2))
    fixture.hubs.state shouldBe Vector(first)
    fixture.hubs.cached shouldBe Vector((first, Hubs.AllRoots))

    fixture.hubs.restore(Vector(second, third))
    fixture.hubs.state shouldBe Vector(second, third)
    fixture.hubs.cached shouldBe Vector.empty
  }

  it should "leave only from declared hubs of the walker's profile and pick among equally near hubs by entity" in {
    val fixture = Fixture()
    fixture.draw("rrrrrrrrr", "....r....")
    fixture.attach(entity(8), tile(0, 0))
    fixture.attach(entity(3), tile(8, 0))
    Vector(5, 6, 9).foreach(id => fixture.attach(entity(id), tile(4, 1)))
    val west = fixture.key(entity = entity(8), profile = Walker, direction = Hub.Direction.To)
    val east = fixture.key(entity = entity(3), profile = Walker, direction = Hub.Direction.To)
    val leaving = fixture.key(entity = entity(5), profile = Walker, direction = Hub.Direction.From)
    val other = fixture.key(entity = entity(6), profile = Walker, direction = Hub.Direction.From)
    val arriving = fixture.key(entity = entity(9), profile = Walker, direction = Hub.Direction.To)
    val carted = fixture.key(entity = entity(9), profile = Cart, direction = Hub.Direction.From)
    Vector(other, west, leaving, east).foreach(fixture.hubs.declare)
    val walk = Vector(PathSearch.Target(step = step(tile(1, 0)), entity = None))
    def walked(): (Option[EntityId], Vector[PathSearch.Step], Long) =
      fixture.route(profile = Walker, from = tile(4, 1), targets = walk) match {
        case PathSearch.Result.Found(target, steps, cost, _) => (target, steps, cost)
        case found                                           => fail(s"Unexpected result [$found]")
      }
    val expected = (Option.empty[EntityId], (Vector(tile(4, 1)) ++ (4 to 1 by -1).map(x => tile(x, 0))).map(step), 1024L)

    fixture.route(
      profile = Walker,
      from = tile(4, 1),
      targets = to(entity(8), tile(0, 0)) ++ to(entity(3), tile(8, 0))
    ) shouldBe PathSearch.Result.Found(
      target = Some(entity(3)),
      steps = (Vector(tile(4, 1)) ++ (4 to 8).map(x => tile(x, 0))).map(step),
      cost = 1280L,
      expanded = 2
    )
    walked() shouldBe expected
    fixture.hubs.cached shouldBe Vector((east, Hubs.AllRoots), (leaving, tile(4, 1).value), (west, Hubs.AllRoots))

    fixture.hubs.remove(leaving)
    walked() shouldBe expected
    fixture.hubs.cached shouldBe Vector((east, Hubs.AllRoots), (other, tile(4, 1).value), (west, Hubs.AllRoots))
    fixture.calls shouldBe Vector.empty

    fixture.hubs.removeEntity(entity(6))
    fixture.hubs.declare(arriving)
    fixture.hubs.declare(carted)
    walked() shouldBe expected
    fixture.hubs.cached shouldBe Vector((east, Hubs.AllRoots), (west, Hubs.AllRoots))
    fixture.calls shouldBe Vector((walk, Long.MaxValue))

    fixture.hubs.restore(Vector(west, carted))
    walked() shouldBe expected
    fixture.hubs.restore(Vector(leaving, carted))
    walked() shouldBe expected
    fixture.hubs.cached shouldBe Vector((leaving, tile(4, 1).value))
    fixture.calls.size shouldBe 2
  }

  it should "order their keys by entity, then layer, then profile, then direction" in {
    val ordered = for {
      found <- Vector(
        EntityId(index = 1, generation = 3),
        EntityId(index = 2, generation = 0),
        EntityId(index = 2, generation = 1)
      )
      layer <- Vector(0, 1)
      profile <- Vector(0, 3)
      direction <- Vector(Hub.Direction.To, Hub.Direction.From)
    } yield Hubs.Key(entity = found, layer = layer, profile = profile, direction = direction)

    Random(3L).shuffle(ordered).sorted shouldBe ordered
  }
}

object HubsSpec {
  def entity(value: Long): EntityId = EntityId.fromValue(value)

  def step(at: TileCoordinate): PathSearch.Step = PathSearch.Step(layer = 0, tile = at)

  def to(target: EntityId, at: TileCoordinate): Vector[PathSearch.Target] =
    Vector(PathSearch.Target(step = step(at), entity = Some(target)))

  final class Fixture {
    private val base = HubTreeSpec.Fixture()
    private val attachments = mutable.TreeMap.empty[EntityId, Vector[TileCoordinate]]
    private val searches = mutable.ArrayBuffer.empty[(Vector[PathSearch.Target], Long)]

    val graph: NetworkGraph = base.graph

    val hubs: Hubs = Hubs(
      size = HubTreeSpec.mapSize,
      registry = base.registry,
      tiles = base.tiles,
      graphOf = _ => base.graph,
      attachmentsOf = attachments.getOrElse(_, Vector.empty)
    )

    def draw(rows: String*): Unit = base.draw(rows*)

    def paint(at: TileCoordinate, symbol: Char): Unit = base.paint(at, symbol)

    def attach(target: EntityId, tiles: TileCoordinate*): Unit =
      attachments(target) = tiles.toVector

    def key(entity: EntityId, profile: Int, direction: Hub.Direction): Hubs.Key =
      Hubs.Key(entity = entity, layer = 0, profile = profile, direction = direction)

    def calls: Vector[(Vector[PathSearch.Target], Long)] = searches.toVector

    def route(
      profile: Int,
      from: TileCoordinate,
      targets: Vector[PathSearch.Target],
      maxCost: Long = Long.MaxValue
    ): PathSearch.Result =
      hubs.route(layer = 0, profile = profile, from = from, targets = targets, maxCost = maxCost) { (rest, limit) =>
        searches += ((rest, limit))
        base.search.search(profile = profile, from = step(from), targets = rest, maxCost = limit)
      }
  }
}
