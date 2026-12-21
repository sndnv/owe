package io.github.sndnv.owe.simulation.movement

import io.github.sndnv.owe.api.entity.EntityContext
import io.github.sndnv.owe.api.entity.EntityType
import io.github.sndnv.owe.api.entity.Phase
import io.github.sndnv.owe.api.entity.WakeRequest
import io.github.sndnv.owe.api.map.Footprint
import io.github.sndnv.owe.api.map.MapSize
import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.api.map.TileOffset
import io.github.sndnv.owe.api.movement.MovementLayer
import io.github.sndnv.owe.api.movement.Transition
import io.github.sndnv.owe.api.placement.Placement
import io.github.sndnv.owe.simulation.map.LayerRegistry
import io.github.sndnv.owe.simulation.map.MapContent
import io.github.sndnv.owe.simulation.map.MapStore
import io.github.sndnv.owe.simulation.store.EntityTypeRegistry
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.mutable
import scala.util.Random

class NetworkGraphSpec extends AnyFlatSpec with Matchers {
  import NetworkGraphSpec.East
  import NetworkGraphSpec.Fixture
  import NetworkGraphSpec.North
  import NetworkGraphSpec.South
  import NetworkGraphSpec.West
  import NetworkGraphSpec.link
  import NetworkGraphSpec.mapSize
  import NetworkGraphSpec.tile

  "A NetworkGraph" should "link the dead ends of a straight road" in {
    val fixture = Fixture()
    fixture.draw("rrrr")

    fixture.graph.junctions shouldBe Vector(
      tile(0, 0) -> Vector(link(direction = East, to = tile(3, 0), arrival = West, movementClass = 1, length = 2)),
      tile(3, 0) -> Vector(link(direction = West, to = tile(0, 0), arrival = East, movementClass = 1, length = 2))
    )
  }

  it should "place nodes at junctions" in {
    val fixture = Fixture()
    fixture.draw(
      "rrrrr",
      "..r..",
      "..r.."
    )

    fixture.graph.junctions shouldBe Vector(
      tile(0, 0) -> Vector(link(direction = East, to = tile(2, 0), arrival = West, movementClass = 1, length = 1)),
      tile(2, 0) -> Vector(
        link(direction = East, to = tile(4, 0), arrival = West, movementClass = 1, length = 1),
        link(direction = South, to = tile(2, 2), arrival = North, movementClass = 1, length = 1),
        link(direction = West, to = tile(0, 0), arrival = East, movementClass = 1, length = 1)
      ),
      tile(4, 0) -> Vector(link(direction = West, to = tile(2, 0), arrival = East, movementClass = 1, length = 1)),
      tile(2, 2) -> Vector(link(direction = North, to = tile(2, 0), arrival = South, movementClass = 1, length = 1))
    )
  }

  it should "place nodes where the class changes and on passages" in {
    val fixture = Fixture()
    fixture.draw(
      "rrgrr",
      ".....",
      "rrsrr"
    )

    fixture.graph.junctions shouldBe Vector(
      tile(0, 0) -> Vector(link(direction = East, to = tile(1, 0), arrival = West, movementClass = 0, length = 0)),
      tile(1, 0) -> Vector(
        link(direction = East, to = tile(2, 0), arrival = West, movementClass = 0, length = 0),
        link(direction = West, to = tile(0, 0), arrival = East, movementClass = 0, length = 0)
      ),
      tile(2, 0) -> Vector(
        link(direction = East, to = tile(3, 0), arrival = West, movementClass = 0, length = 0),
        link(direction = West, to = tile(1, 0), arrival = East, movementClass = 0, length = 0)
      ),
      tile(3, 0) -> Vector(
        link(direction = East, to = tile(4, 0), arrival = West, movementClass = 0, length = 0),
        link(direction = West, to = tile(2, 0), arrival = East, movementClass = 0, length = 0)
      ),
      tile(4, 0) -> Vector(link(direction = West, to = tile(3, 0), arrival = East, movementClass = 0, length = 0)),
      tile(0, 2) -> Vector(link(direction = East, to = tile(2, 2), arrival = West, movementClass = 1, length = 1)),
      tile(2, 2) -> Vector(
        link(direction = East, to = tile(4, 2), arrival = West, movementClass = 1, length = 1),
        link(direction = West, to = tile(0, 2), arrival = East, movementClass = 1, length = 1)
      ),
      tile(4, 2) -> Vector(link(direction = West, to = tile(2, 2), arrival = East, movementClass = 1, length = 1))
    )
    fixture.tiles.hasPassage(layer = 1, tile = tile(2, 2)) shouldBe true
    fixture.tiles.hasPassage(layer = 1, tile = tile(1, 2)) shouldBe false
  }

  it should "place nodes on tiles where any of the passages uses its layer" in {
    val fixture = Fixture()
    fixture.draw("rrlrr")

    fixture.graph.junctions shouldBe Vector(
      tile(0, 0) -> Vector(link(direction = East, to = tile(2, 0), arrival = West, movementClass = 1, length = 1)),
      tile(2, 0) -> Vector(
        link(direction = East, to = tile(4, 0), arrival = West, movementClass = 1, length = 1),
        link(direction = West, to = tile(0, 0), arrival = East, movementClass = 1, length = 1)
      ),
      tile(4, 0) -> Vector(link(direction = West, to = tile(2, 0), arrival = East, movementClass = 1, length = 1))
    )
    fixture.tiles.hasPassage(layer = 0, tile = tile(2, 0)) shouldBe true
    fixture.tiles.hasPassage(layer = 2, tile = tile(2, 0)) shouldBe true
  }

  it should "give a loop without other nodes one node on its first tile" in {
    val loop = Fixture()
    loop.draw(
      "rrr",
      "r.r",
      "rrr"
    )
    val block = Fixture()
    block.draw(
      ".rr",
      ".rr"
    )

    loop.graph.junctions shouldBe Vector(
      tile(0, 0) -> Vector(
        link(direction = East, to = tile(0, 0), arrival = South, movementClass = 1, length = 7),
        link(direction = South, to = tile(0, 0), arrival = East, movementClass = 1, length = 7)
      )
    )
    block.graph.junctions shouldBe Vector(
      tile(1, 0) -> Vector(
        link(direction = East, to = tile(1, 0), arrival = South, movementClass = 1, length = 3),
        link(direction = South, to = tile(1, 0), arrival = East, movementClass = 1, length = 3)
      )
    )
  }

  it should "not add a node to a loop that has a junction" in {
    val fixture = Fixture()
    fixture.draw(
      "rrrr",
      "r.r.",
      "rrr."
    )

    fixture.graph.junctions shouldBe Vector(
      tile(2, 0) -> Vector(
        link(direction = East, to = tile(3, 0), arrival = West, movementClass = 0, length = 0),
        link(direction = South, to = tile(2, 0), arrival = West, movementClass = 1, length = 7),
        link(direction = West, to = tile(2, 0), arrival = South, movementClass = 1, length = 7)
      ),
      tile(3, 0) -> Vector(link(direction = West, to = tile(2, 0), arrival = East, movementClass = 0, length = 0))
    )
  }

  it should "keep isolated tiles as nodes without links" in {
    val fixture = Fixture()
    fixture.draw(
      "...",
      ".g."
    )

    fixture.graph.junctions shouldBe Vector(tile(1, 1) -> Vector.empty)
    fixture.graph.networkAt(tile(1, 1)) shouldBe 1
    fixture.graph.networkAt(tile(0, 0)) shouldBe 0
    fixture.graph.keyAt(tile(0, 0)) shouldBe NetworkGraph.Unlabelled
  }

  it should "number networks in row-major order of their first tiles and report the changed ones" in {
    val fixture = Fixture()
    val a = tile(0, 0).value
    val b = tile(5, 0).value
    val c = tile(2, 3).value

    fixture.draw(
      "r....r",
      "r....r",
      "......",
      "..rr.."
    ) shouldBe NetworkGraph.Change(touched = Vector.empty, shifted = Vector.empty, relabelled = Vector.empty)
    fixture.networksOf(tile(0, 1), tile(5, 1), tile(3, 3)) shouldBe Vector(1, 2, 3)

    fixture.set(tile(4, 0), 'r') shouldBe NetworkGraph.Change(touched = Vector(b), shifted = Vector.empty, relabelled = Vector(b))
    fixture.networksOf(tile(0, 1), tile(5, 1), tile(3, 3)) shouldBe Vector(1, 2, 3)

    fixture
      .set(tile(2, 1), 'r') shouldBe NetworkGraph.Change(touched = Vector.empty, shifted = Vector(c), relabelled = Vector.empty)
    fixture.networksOf(tile(0, 1), tile(5, 1), tile(2, 1), tile(3, 3)) shouldBe Vector(1, 2, 3, 4)

    fixture.set(tile(1, 1), 'g') shouldBe NetworkGraph.Change(
      touched = Vector(a, tile(2, 1).value),
      shifted = Vector(c),
      relabelled = Vector(tile(2, 1).value)
    )
    fixture.networksOf(tile(0, 1), tile(5, 1), tile(2, 1), tile(3, 3)) shouldBe Vector(1, 2, 1, 3)

    fixture.set(tile(1, 1), '.') shouldBe NetworkGraph.Change(touched = Vector(a), shifted = Vector(c), relabelled = Vector(a))
    fixture.networksOf(tile(0, 1), tile(5, 1), tile(2, 1), tile(3, 3)) shouldBe Vector(1, 2, 3, 4)

    fixture.set(tile(1, 1), 'r') shouldBe NetworkGraph.Change(
      touched = Vector(a, tile(2, 1).value),
      shifted = Vector(c),
      relabelled = Vector(tile(2, 1).value)
    )
    fixture.set(tile(4, 0), '.') shouldBe NetworkGraph.Change(
      touched = Vector(tile(4, 0).value),
      shifted = Vector.empty,
      relabelled = Vector(tile(4, 0).value)
    )
    fixture.graph.rankOf(b) shouldBe 2
    fixture.graph.rankOf(tile(9, 9).value) shouldBe 0
    fixture.graph.rankOf(tile(1, 0).value) shouldBe 0
    fixture.graph.rankOf(NetworkGraph.Unlabelled) shouldBe 0
  }

  it should "report a touched network that keeps its first tile but changes its number as shifted" in {
    val fixture = Fixture()
    val a = tile(0, 0).value
    val b = tile(2, 2).value

    fixture.draw(
      "r.....",
      "......",
      "..rrrr"
    ): Unit
    fixture.networksOf(tile(0, 0), tile(2, 2)) shouldBe Vector(1, 2)

    fixture.graph.rebuild(
      Vector(tile(0, 0), tile(5, 2)).flatMap(at => fixture.paint(at, '.'))
    ) shouldBe NetworkGraph.Change(touched = Vector(a, b), shifted = Vector(b), relabelled = Vector(a))
    fixture.networksOf(tile(0, 0), tile(2, 2)) shouldBe Vector(0, 1)
  }

  it should "match a brute-force build after every change" in {
    val fixture = Fixture()
    val random = Random(7L)
    val symbols = Vector('.', '.', 'r', 'r', 'r', 'r', 'g', 's', 'l')
    var renumbered = 0
    var split = 0
    var merged = 0
    var firstChanged = 0

    (0 until 400).foreach { step =>
      val before = MapContent.rowMajor(mapSize).map(found => (fixture.graph.networkAt(found), fixture.graph.keyAt(found)))
      val count = if (step % 10 == 9) 1 + random.nextInt(24) else 1 + random.nextInt(4)
      val changed = Vector.fill(count)(tile(random.nextInt(12), random.nextInt(8))).distinct.flatMap { found =>
        fixture.paint(found, symbols(random.nextInt(symbols.size)))
      }
      val change = fixture.graph.rebuild(changed)
      val after = MapContent.rowMajor(mapSize).map(fixture.graph.networkAt)
      val expected = NetworkOracle.of(
        size = mapSize,
        classOf = fixture.tiles.classAt(0, _),
        passageAt = fixture.tiles.hasPassage(0, _)
      )
      val fresh = NetworkGraph(size = mapSize, layer = 0, tiles = fixture.tiles)
      fresh.rebuild(MapContent.rowMajor(mapSize)): Unit
      val unchanged = before.zip(after).zip(MapContent.rowMajor(mapSize)).collect {
        case (((network, key), current), found) if network != 0 && !changed.contains(found) => (key, current)
      }
      val keys = MapContent.rowMajor(mapSize).map(fixture.graph.keyAt)
      val moved = before.zip(keys).zip(MapContent.rowMajor(mapSize)).collect {
        case (((network, key), current), found) if network != 0 && !changed.contains(found) && key != current => key
      }

      withClue(s"step [$step]: ") {
        fixture.graph.junctions shouldBe expected.junctions
        after shouldBe expected.networks
        fresh.junctions shouldBe fixture.graph.junctions
        fresh.networks shouldBe fixture.graph.networks
        MapContent.rowMajor(mapSize).map(fresh.keyAt) shouldBe keys
        before.zip(after).zip(MapContent.rowMajor(mapSize)).filter { case (((network, key), current), found) =>
          network != 0 && current != 0 && network != current && !changed.contains(found) &&
          !(change.relabelled ++ change.shifted).contains(key)
        } shouldBe Vector.empty
        change.shifted.foreach { key =>
          val members = before.zip(after).filter(_._1._2 == key)
          members.exists((earlier, current) => earlier._1 != current) shouldBe true
        }
        change.touched.forall(key => before.exists(_._2 == key)) shouldBe true
        change.relabelled shouldBe change.touched.filter(key => moved.contains(key) || !keys.contains(key))
      }
      renumbered += change.shifted.size
      split += unchanged.map(_._1).distinct.count(key => unchanged.filter(_._1 == key).map(_._2).distinct.size > 1)
      merged += unchanged.map(_._2).distinct.count(network => unchanged.filter(_._2 == network).map(_._1).distinct.size > 1)
      firstChanged += change.touched.count(key => changed.contains(TileCoordinate.fromValue(key)))
    }

    renumbered should be > 10
    split should be > 10
    merged should be > 10
    firstChanged should be > 10
    fixture.graph.junctions.size should be > 10
  }

  it should "keep a loop's only node on its first tile while the loop gains and loses junctions" in {
    val fixture = Fixture()
    fixture.draw(
      "......",
      ".rrr..",
      ".r.r..",
      ".rrr.."
    ): Unit
    val changes = Vector(
      tile(4, 2) -> 'r',
      tile(4, 2) -> '.',
      tile(2, 1) -> '.',
      tile(2, 1) -> 'r',
      tile(1, 1) -> '.',
      tile(1, 1) -> 'r',
      tile(2, 2) -> 'r',
      tile(2, 2) -> '.',
      tile(3, 3) -> 'g',
      tile(3, 3) -> 'r',
      tile(2, 3) -> 's',
      tile(2, 3) -> 'r'
    )

    val nodes = changes.map { (at, symbol) =>
      fixture.set(at, symbol): Unit
      val expected = NetworkOracle.of(
        size = mapSize,
        classOf = fixture.tiles.classAt(0, _),
        passageAt = fixture.tiles.hasPassage(0, _)
      )
      withClue(s"after [${at.x}, ${at.y}] became [$symbol]: ") {
        fixture.graph.junctions shouldBe expected.junctions
        fixture.graph.networks shouldBe expected.networks
      }
      fixture.graph.junctions.map(_._1)
    }

    nodes.count(_ == Vector(tile(1, 1))) shouldBe 6
  }

  it should "look only at the tiles around a change on a large network" in {
    val size = MapSize(width = 64, height = 64)
    val fixture = Fixture(size)
    val lattice = MapContent.rowMajor(size).filter(found => found.x % 8 == 0 || found.y % 8 == 0)
    fixture.graph.rebuild(lattice.flatMap(fixture.paint(_, 'r'))): Unit
    def edit(at: TileCoordinate, symbol: Char): NetworkGraph.Change = {
      val change = fixture.set(at, symbol)
      val expected =
        NetworkOracle.of(size = size, classOf = fixture.tiles.classAt(0, _), passageAt = fixture.tiles.hasPassage(0, _))
      withClue(s"after [${at.x}, ${at.y}] became [$symbol]: ") {
        fixture.graph.visited should be < lattice.size / 4
        fixture.graph.junctions shouldBe expected.junctions
        fixture.graph.networks shouldBe expected.networks
      }
      change
    }
    val unchanged = NetworkGraph.Change(touched = Vector(0), shifted = Vector.empty, relabelled = Vector.empty)

    edit(tile(36, 40), '.') shouldBe unchanged
    edit(tile(36, 40), 'r') shouldBe unchanged
    edit(tile(4, 0), '.') shouldBe unchanged
    edit(tile(4, 0), 'r') shouldBe unchanged
    edit(tile(36, 41), 'r') shouldBe unchanged
    edit(tile(36, 42), 'r') shouldBe unchanged
    edit(tile(36, 41), '.') shouldBe NetworkGraph.Change(touched = Vector(0), shifted = Vector.empty, relabelled = Vector(0))
  }

  it should "walk every stretch like a brute-force walk after every change" in {
    val fixture = Fixture()
    val random = Random(11L)
    val symbols = Vector('.', '.', 'r', 'r', 'r', 'r', 'g', 's', 'l')
    val offsets = Vector((0, -1), (1, 0), (0, 1), (-1, 0))
    var walked = 0

    (0 until 200).foreach { step =>
      val changed = Vector.fill(1 + random.nextInt(4))(tile(random.nextInt(12), random.nextInt(8))).distinct.flatMap { found =>
        fixture.paint(found, symbols(random.nextInt(symbols.size)))
      }
      fixture.graph.rebuild(changed): Unit
      val network = MapContent.rowMajor(mapSize).filter(fixture.tiles.classAt(0, _) != 0)
      val nodes = NetworkOracle
        .of(size = mapSize, classOf = fixture.tiles.classAt(0, _), passageAt = fixture.tiles.hasPassage(0, _))
        .junctions
        .map(_._1)
      def next(from: TileCoordinate, direction: Int): Option[TileCoordinate] = {
        val (dx, dy) = offsets(direction)
        val (x, y) = (from.x + dx, from.y + dy)
        Option.when(x >= 0 && y >= 0 && x < mapSize.width && y < mapSize.height)(tile(x, y)).filter(network.contains)
      }

      network.foreach { origin =>
        val directions = offsets.indices.toVector.filter(next(origin, _).isDefined)
        withClue(s"step [$step], tile [${origin.x}, ${origin.y}]: ") {
          fixture.graph.directionsFrom(origin) shouldBe directions
          directions.foreach { direction =>
            val path = mutable.ArrayBuffer(origin) ++ next(origin, direction)
            while (path.last != origin && !nodes.contains(path.last)) {
              path += offsets.indices.flatMap(next(path.last, _)).filterNot(_ == path(path.size - 2)).head
            }
            fixture.graph.stretch(origin, direction) shouldBe path.tail.toVector
            walked += 1
          }
        }
      }
    }

    walked should be > 2000
  }
}

object NetworkGraphSpec {
  val mapSize: MapSize = MapSize(width = 20, height = 12)

  val North: Int = 0
  val East: Int = 1
  val South: Int = 2
  val West: Int = 3

  val Street: MovementLayer =
    MovementLayer(name = "test.street", kind = MovementLayer.Kind.Network, classes = Vector("road", "gate"))
  val Yard: MovementLayer = MovementLayer(name = "test.yard", kind = MovementLayer.Kind.Grid, classes = Vector("paved"))
  val Pier: MovementLayer = MovementLayer(name = "test.pier", kind = MovementLayer.Kind.Grid, classes = Vector("deck"))
  val Stairs: Transition = Transition(name = "test.stairs", from = Street.name, to = Yard.name, cost = 256)
  val Ramp: Transition = Transition(name = "test.ramp", from = Yard.name, to = Pier.name, cost = 128)

  final class Surfaced(typeName: String, surfaces: Vector[Placement.Surface], passages: Vector[Placement.Passage])
      extends EntityType(
        name = typeName,
        phase = Phase.Terrain,
        placement = Some(
          Placement(
            variants = Vector(Placement.Variant(footprint = Footprint.rectangle(width = 1, height = 1), passages = passages)),
            surfaces = surfaces
          )
        )
      ) {
    override def update(context: EntityContext.Update): WakeRequest = WakeRequest.Never
  }

  val Paving: Surfaced =
    Surfaced(typeName = "test.paving", surfaces = Vector(Placement.Surface(Street.name, "road")), passages = Vector.empty)
  val Barrier: Surfaced =
    Surfaced(typeName = "test.barrier", surfaces = Vector(Placement.Surface(Street.name, "gate")), passages = Vector.empty)
  val Steps: Surfaced = Surfaced(
    typeName = "test.steps",
    surfaces = Vector(Placement.Surface(Street.name, "road"), Placement.Surface(Yard.name, "paved")),
    passages = Vector(Placement.Passage(Stairs.name, TileOffset(0, 0)))
  )
  val Landing: Surfaced = Surfaced(
    typeName = "test.landing",
    surfaces = Vector(
      Placement.Surface(Street.name, "road"),
      Placement.Surface(Yard.name, "paved"),
      Placement.Surface(Pier.name, "deck")
    ),
    passages = Vector(Placement.Passage(Stairs.name, TileOffset(0, 0)), Placement.Passage(Ramp.name, TileOffset(0, 0)))
  )

  def tile(x: Int, y: Int): TileCoordinate = TileCoordinate(x = x, y = y)

  def link(direction: Int, to: TileCoordinate, arrival: Int, movementClass: Int, length: Int): NetworkGraph.Link =
    NetworkGraph.Link(direction = direction, to = to, arrival = arrival, movementClass = movementClass, length = length)

  final class Fixture(size: MapSize = mapSize) {
    val registry: MovementRegistry = MovementRegistry(
      movementLayers = Seq(Street, Yard, Pier),
      costProfiles = Seq.empty,
      moduleTransitions = Seq(Stairs, Ramp),
      tileLayers = LayerRegistry(Seq.empty),
      registry = EntityTypeRegistry(Seq(Paving, Barrier, Steps, Landing))
    )
    val tiles: MovementTiles =
      MovementTiles(mapStore = MapStore(MapContent.flat(size), LayerRegistry(Seq.empty)), registry = registry)
    val graph: NetworkGraph = NetworkGraph(size = size, layer = 0, tiles = tiles)

    def paint(at: TileCoordinate, symbol: Char): Option[TileCoordinate] = {
      val changed = symbol match {
        case 'r' => tiles.refresh(tile = at, surfaceOf = Some(0), transitions = Vector.empty)
        case 'g' => tiles.refresh(tile = at, surfaceOf = Some(1), transitions = Vector.empty)
        case 's' => tiles.refresh(tile = at, surfaceOf = Some(2), transitions = Vector(0))
        case 'l' => tiles.refresh(tile = at, surfaceOf = Some(3), transitions = Vector(0, 1))
        case _   => tiles.refresh(tile = at, surfaceOf = None, transitions = Vector.empty)
      }
      Option.when(changed.contains(0))(at)
    }

    def draw(rows: String*): NetworkGraph.Change =
      graph.rebuild(rows.toVector.zipWithIndex.flatMap { (row, y) =>
        row.toVector.zipWithIndex.flatMap((symbol, x) => paint(tile(x, y), symbol))
      })

    def set(at: TileCoordinate, symbol: Char): NetworkGraph.Change =
      graph.rebuild(paint(at, symbol).toVector)

    def networksOf(found: TileCoordinate*): Vector[Int] =
      found.toVector.map(graph.networkAt)
  }
}
