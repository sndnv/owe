package io.github.sndnv.owe.simulation

import io.github.sndnv.owe.api.core.FactionId
import io.github.sndnv.owe.api.core.SpaceId
import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.effect.AreaEffect
import io.github.sndnv.owe.api.entity.EntityContext
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.entity.EntityType
import io.github.sndnv.owe.api.entity.Phase
import io.github.sndnv.owe.api.entity.WakeRequest
import io.github.sndnv.owe.api.event.EventHandler
import io.github.sndnv.owe.api.input.ActionHandler
import io.github.sndnv.owe.api.input.CoreAction
import io.github.sndnv.owe.api.input.InputAction
import io.github.sndnv.owe.api.input.InputResult
import io.github.sndnv.owe.api.input.Outcome
import io.github.sndnv.owe.api.input.Payload
import io.github.sndnv.owe.api.input.PlayerId
import io.github.sndnv.owe.api.input.Routing
import io.github.sndnv.owe.api.map.Footprint
import io.github.sndnv.owe.api.map.MapSize
import io.github.sndnv.owe.api.map.Orientation
import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.api.map.TileLayer
import io.github.sndnv.owe.api.map.TileLayers
import io.github.sndnv.owe.api.map.TileOffset
import io.github.sndnv.owe.api.map.TileRectangle
import io.github.sndnv.owe.api.module.EngineApi
import io.github.sndnv.owe.api.module.GameModule
import io.github.sndnv.owe.api.module.ModuleId
import io.github.sndnv.owe.api.module.migration.ColumnState
import io.github.sndnv.owe.api.module.migration.ModuleMigration
import io.github.sndnv.owe.api.movement.CostProfile
import io.github.sndnv.owe.api.movement.MovementLayer
import io.github.sndnv.owe.api.movement.PathingSettings
import io.github.sndnv.owe.api.movement.Transition
import io.github.sndnv.owe.api.placement.Placement
import io.github.sndnv.owe.api.placement.PlacementCondition
import io.github.sndnv.owe.api.placement.PlacementHandler
import io.github.sndnv.owe.api.placement.UndoSettings
import io.github.sndnv.owe.api.random.RandomPurpose
import io.github.sndnv.owe.api.system.SimulationSystem
import io.github.sndnv.owe.api.system.SystemStage
import io.github.sndnv.owe.api.system.SystemView
import io.github.sndnv.owe.simulation.map.MapContent
import org.scalactic.source.Position
import org.scalatest.Assertion
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.immutable.SortedMap
import scala.collection.mutable
import scala.util.Random

class SimulationMovementSpec extends AnyFlatSpec with Matchers {
  import SimulationMovementSpec.Ground
  import SimulationMovementSpec.Harbor
  import SimulationMovementSpec.Observation
  import SimulationMovementSpec.content
  import SimulationMovementSpec.mapSize

  "A Simulation" should "keep movement classes, passages and versions consistent with placements and terrain" in {
    val (state, caches, outcomes, seen) = scenario(partitions = 2)

    outcomes.count(_ == Outcome.Accepted) should be > 25
    outcomes.count(_ != Outcome.Accepted) should be > 0
    caches.spaces.head.classes.map(_.count(_ != 0)).forall(_ > 10) shouldBe true
    seen shouldBe Vector("harbor.mooring", "harbor.steps")
    state.spaces.head.movement.map(_.layers.map(_.versions.sum).forall(_ > 10)) shouldBe Some(true)
  }

  it should "give the same results for every partition count" in {
    val results = (1 to 4).map(scenario)

    results.distinct.size shouldBe 1
  }

  it should "count each height, terrain and passage change in the chunks and layers it affects" in {
    val module = Harbor()
    val simulation = create(module)
    val corner = TileCoordinate(x = 1, y = 1)
    val east = TileCoordinate(x = 20, y = 2)
    val way = put(simulation = simulation, entityType = module.Way, origin = TileCoordinate(x = 5, y = 5))
    module.at(0L)(_.setHeight(corner, 1))
    module.at(1L)(_.setHeight(corner, 1))
    module.at(2L)(_.set(layer = Ground.terrain, tile = TileCoordinate(x = 2, y = 2), value = 4))
    module.at(3L)(_.set(layer = Ground.terrain, tile = TileCoordinate(x = 2, y = 2), value = 4))
    module.at(4L)(_.set(layer = Ground.terrain, tile = TileCoordinate(x = 5, y = 5), value = 4))
    module.at(5L)(_.set(layer = Ground.level, tile = corner, value = 7))
    module.at(6L)(_.set(layer = Ground.terrain, tile = east, value = 2))
    module.at(7L)(_.set(layer = Ground.depth, tile = east, value = 2))

    val start = versions(simulation)
    val changes = (0 until 8).map { _ =>
      val before = versions(simulation)
      simulation.step()
      versions(simulation).zip(before).map((after, earlier) => after.zip(earlier).map(_ - _))
    }

    def bumped(layers: (Int, Int)*): Vector[Vector[Long]] =
      Vector.tabulate(3, mapSize.chunkCount)((layer, chunk) => if (layers.contains((layer, chunk))) 1L else 0L)

    start shouldBe Vector(Vector(1L, 0L, 1L, 0L, 0L, 3L), Vector(0L, 0L, 1L, 0L, 0L, 2L), Vector(1L, 0L, 1L, 0L, 0L, 2L))
    changes shouldBe Vector(
      bumped((0, 0), (1, 0), (2, 0)),
      bumped(),
      bumped((0, 0)),
      bumped(),
      bumped(),
      bumped(),
      bumped((0, 1)),
      bumped((1, 1))
    )

    val dock = put(simulation = simulation, entityType = module.Dock, origin = TileCoordinate(x = 8, y = 8))
    simulation.caches().spaces.head.passages should contain(TileCoordinate(x = 9, y = 8) -> Vector("harbor.mooring"))
    changed(versions(simulation), changes.foldLeft(start)(add)) shouldBe Vector((0, 0), (1, 0))

    val landing = versions(simulation)
    put(simulation = simulation, entityType = module.Landing, origin = TileCoordinate(x = 21, y = 9)): Unit
    changed(versions(simulation), landing) shouldBe Vector((0, 1), (1, 1), (2, 1))

    val demolished = versions(simulation)
    demolish(simulation = simulation, area = TileRectangle(origin = TileCoordinate(x = 5, y = 5), width = 5, height = 4))
    simulation.step()
    changed(versions(simulation), demolished) shouldBe Vector((0, 0), (1, 0), (2, 0))
    simulation.inspect(SpaceId(0))(_.isAlive(way)) shouldBe false
    simulation.inspect(SpaceId(0))(_.isAlive(dock)) shouldBe false
    classAt(simulation = simulation, layer = 0, tile = TileCoordinate(x = 5, y = 5)) shouldBe 4
  }

  it should "reject terrain values that are not classes of their movement layers" in {
    def rejectsWrite(layer: TileLayer.OfInt, value: Int)(using Position): Assertion = {
      val module = Harbor()
      val simulation = create(module)
      module.at(0L)(_.set(layer = layer, tile = TileCoordinate(x = 3, y = 3), value = value))
      an[IllegalArgumentException] should be thrownBy simulation.step()
    }
    def edited(layer: String, value: Int): MapContent =
      content.copy(layers =
        (content.layers :+ ColumnState.IntValues("harbor.level", Vector.fill(mapSize.width * mapSize.height)(0))).map {
          case ColumnState.IntValues(`layer`, values) => ColumnState.IntValues(layer, values.updated(41, value))
          case other                                  => other
        }
      )

    rejectsWrite(Ground.terrain, 5)
    rejectsWrite(Ground.terrain, -1)
    rejectsWrite(Ground.depth, 4)
    an[IllegalArgumentException] should be thrownBy create(module = Harbor(), map = edited(layer = "harbor.terrain", value = 5))
    an[IllegalArgumentException] should be thrownBy create(module = Harbor(), map = edited(layer = "harbor.depth", value = -1))
    noException should be thrownBy create(module = Harbor(), map = edited(layer = "harbor.level", value = 99))

    val simulation = create(Harbor())
    simulation.step()
    val state = simulation.snapshot()
    an[IllegalArgumentException] should be thrownBy Simulation.restore(
      module = Harbor(),
      state = state.copy(spaces = state.spaces.map { space =>
        space.copy(map = space.map.map { stored =>
          stored.copy(layers = stored.layers.map {
            case ColumnState.IntValues("harbor.terrain", values) => ColumnState.IntValues("harbor.terrain", values.updated(0, 9))
            case other                                           => other
          })
        })
      }),
      settings = settings(1)
    )
  }

  it should "restore movement state only where the module and the map expect it" in {
    val simulation = create(Harbor())
    simulation.step()
    val state = simulation.snapshot()
    val stored = state.spaces.head.movement.getOrElse(fail("No movement state"))
    def rejects(module: Harbor, edit: SimulationState.Space => SimulationState.Space)(using Position): Assertion =
      an[IllegalArgumentException] should be thrownBy Simulation.restore(
        module = module,
        state = state.copy(spaces = state.spaces.map(edit)),
        settings = settings(1)
      )
    def layers(edit: Vector[SimulationState.LayerVersions] => Vector[SimulationState.LayerVersions])(
      space: SimulationState.Space
    ): SimulationState.Space =
      space.copy(movement = space.movement.map(found => found.copy(layers = edit(found.layers))))

    noException should be thrownBy Simulation.restore(module = Harbor(), state = state, settings = settings(1))
    rejects(Harbor(), _.copy(movement = None))
    rejects(Harbor(), space => if (space.space == SpaceId(1)) space.copy(movement = Some(stored)) else space)
    rejects(Harbor(layered = false), identity)
    rejects(Harbor(), layers(_.reverse))
    rejects(Harbor(), layers(_.map(found => found.copy(layer = s"${found.layer}.renamed"))))
    rejects(Harbor(), layers(_.tail))
    rejects(Harbor(), layers(_.map(found => found.copy(versions = found.versions.tail))))
    rejects(Harbor(), layers(_.map(found => found.copy(versions = found.versions.updated(0, -1L)))))
  }

  it should "keep no movement state for modules without movement layers" in {
    val simulation = create(Harbor(layered = false))
    simulation.step()

    simulation.snapshot().spaces.map(_.movement) shouldBe Vector(None, None)
    simulation.caches().spaces.head.classes shouldBe Vector.empty
    simulation.caches().spaces.head.passages shouldBe Vector.empty
  }

  private def scenario(partitions: Int): (SimulationState, SimulationCaches, Vector[Outcome], Vector[String]) = {
    val module = Harbor(automatic = true)
    val simulation = create(module = module, partitions = partitions)
    val random = Random(11L)
    def origin(): TileCoordinate = TileCoordinate(x = random.nextInt(mapSize.width), y = random.nextInt(mapSize.height))
    var previous = observe(simulation)
    val seen = mutable.TreeSet.empty[String]
    val outcomes = (0 until 80).toVector.flatMap { tick =>
      val outcome = Option.when(tick % 2 == 0) {
        val action = (tick / 2) % 8 match {
          case 0 =>
            CoreAction.PlaceLine(
              entityType = module.Way.name,
              from = origin(),
              to = origin(),
              routing = if (tick % 4 == 0) Routing.Straight else Routing.LShape
            )
          case 1 => CoreAction.Place(entityType = module.Gate.name, origin = origin(), orientation = None)
          case 2 =>
            CoreAction.PlaceArea(
              entityType = module.House.name,
              area = TileRectangle(origin = origin(), width = 4, height = 3)
            )
          case 3 =>
            CoreAction.Place(
              entityType = module.Dock.name,
              origin = origin(),
              orientation = Some(Orientation.fromOrdinal(random.nextInt(4)))
            )
          case 4 => CoreAction.Place(entityType = module.Landing.name, origin = origin(), orientation = None)
          case 5 => CoreAction.Demolish(TileRectangle(origin = origin(), width = 6, height = 5))
          case 6 => CoreAction.Undo((tick - 4 - 2 * random.nextInt(2)).toLong)
          case _ => CoreAction.Place(entityType = module.Way.name, origin = origin(), orientation = None)
        }
        val before = simulation.snapshot()
        simulation.probe(space = SpaceId(0), player = PlayerId(1), action = action): Unit
        simulation.snapshot() shouldBe before
        simulation
          .submit(
            Seq(
              InputAction(
                tick = Tick(tick.toLong),
                player = PlayerId(1),
                sequence = tick.toLong,
                space = SpaceId(0),
                payload = Payload.Core(action)
              )
            )
          )
          .head
          .outcome
      }
      simulation.step()
      val current = observe(simulation)
      verify(simulation = simulation, module = module, current = current, previous = previous, exact = tick % 2 == 0)
      seen ++= current.passages.flatMap(_._2)
      previous = current
      if (tick % 20 == 19) {
        val restored =
          Simulation.restore(module = Harbor(automatic = true), state = simulation.snapshot(), settings = settings(1))
        restored.caches() shouldBe simulation.caches()
        restored.snapshot() shouldBe simulation.snapshot(): Unit
      }
      outcome
    }
    (simulation.snapshot(), simulation.caches(), outcomes, seen.toVector)
  }

  private def observe(simulation: Simulation): Observation = {
    val space = simulation.caches().spaces.head
    val state = simulation.snapshot().spaces.head
    Observation(
      classes = space.classes,
      passages = space.passages,
      heights = state.map.map(_.heights).getOrElse(fail("No map")),
      versions = state.movement.map(_.layers.map(_.versions)).getOrElse(fail("No movement state"))
    )
  }

  private def verify(
    simulation: Simulation,
    module: Harbor,
    current: Observation,
    previous: Observation,
    exact: Boolean
  ): Unit =
    simulation.inspect(SpaceId(0)) { view =>
      val tiles = MapContent.rowMajor(mapSize)
      val expectedClasses = module.movementLayers.toVector.map { layer =>
        tiles.map { tile =>
          val occupant = view.occupant(tile)
          if (occupant.isEmpty) layer.terrain.fold(0)(view.get(_, tile))
          else
            view
              .typeOf(occupant)
              .placement
              .toVector
              .flatMap(_.surfaces)
              .find(_.layer == layer.name)
              .fold(0)(surface => layer.classValue(surface.movementClass))
        }
      }
      val expectedPassages = module.entityTypes.toVector
        .flatMap { entityType =>
          val found = Vector.newBuilder[EntityId]
          view.foreach(entityType)(found += _)
          found.result().flatMap { id =>
            val placed = view.placementOf(id)
            entityType.placement.toVector.flatMap(
              _.oriented(placed.variant, placed.orientation).passages.map(passage =>
                TileCoordinate(
                  x = placed.origin.x + passage.offset.dx,
                  y = placed.origin.y + passage.offset.dy
                ) -> passage.transition
              )
            )
          }
        }
        .sortBy((tile, transition) => (tile.value, module.transitions.indexWhere(_.name == transition)))
        .foldLeft(Vector.empty[(TileCoordinate, Vector[String])]) { case (grouped, (tile, transition)) =>
          grouped.lastOption match {
            case Some((last, transitions)) if last == tile => grouped.init :+ (tile -> (transitions :+ transition))
            case _                                         => grouped :+ (tile -> Vector(transition))
          }
        }

      withClue(s"tick [${view.tick.value}]: ") {
        current.classes shouldBe expectedClasses
        current.passages shouldBe expectedPassages
        module.movementLayers.indices.foreach { layer =>
          (0 until mapSize.chunkCount).foreach { chunk =>
            val inChunk = tiles.indices.filter(index => mapSize.chunkIndex(tiles(index)) == chunk)
            val classes = inChunk.exists(index => current.classes(layer)(index) != previous.classes(layer)(index))
            val heights = inChunk.exists(index => current.heights(index) != previous.heights(index))
            def touching(passages: Vector[(TileCoordinate, Vector[String])]): Vector[(TileCoordinate, String)] =
              passages.flatMap((tile, transitions) => transitions.map(tile -> _)).filter { (tile, transition) =>
                val found = module.transitions.find(_.name == transition).getOrElse(fail(s"Unknown [$transition]"))
                mapSize.chunkIndex(tile) == chunk && Seq(found.from, found.to).contains(module.movementLayers(layer).name)
              }
            val passages = touching(current.passages) != touching(previous.passages)
            val bumped = current.versions(layer)(chunk) != previous.versions(layer)(chunk)
            withClue(s"layer [$layer], chunk [$chunk]: ") {
              current.versions(layer)(chunk) should be >= previous.versions(layer)(chunk)
              val expected = if (exact) Some(classes || passages) else Option.when(classes || heights || passages)(true)
              expected.foreach(bumped shouldBe _)
            }
          }
        }
      }
    }

  private def versions(simulation: Simulation): Vector[Vector[Long]] =
    simulation.snapshot().spaces.head.movement.map(_.layers.map(_.versions)).getOrElse(fail("No movement state"))

  private def add(first: Vector[Vector[Long]], second: Vector[Vector[Long]]): Vector[Vector[Long]] =
    first.zip(second).map((left, right) => left.zip(right).map(_ + _))

  private def changed(after: Vector[Vector[Long]], before: Vector[Vector[Long]]): Vector[(Int, Int)] =
    for {
      layer <- after.indices.toVector
      chunk <- after(layer).indices
      if after(layer)(chunk) != before(layer)(chunk)
    } yield (layer, chunk)

  private def classAt(simulation: Simulation, layer: Int, tile: TileCoordinate): Int =
    simulation.caches().spaces.head.classes(layer)(tile.y * mapSize.width + tile.x)

  private def put(simulation: Simulation, entityType: EntityType, origin: TileCoordinate): EntityId =
    simulation.place(
      space = SpaceId(0),
      entityType = entityType,
      origin = origin,
      orientation = Orientation.Rotated0,
      variant = 0,
      faction = FactionId.Empty,
      wake = WakeRequest.Never
    )(_ => ())

  private def demolish(simulation: Simulation, area: TileRectangle): Assertion =
    simulation.submit(
      Seq(
        InputAction(
          tick = simulation.tick,
          player = PlayerId(1),
          sequence = 1L,
          space = SpaceId(0),
          payload = Payload.Core(CoreAction.Demolish(area))
        )
      )
    ) shouldBe Seq(InputResult(player = PlayerId(1), sequence = 1L, outcome = Outcome.Accepted))

  private def settings(partitions: Int): SimulationSettings =
    SimulationSettings(partitions = partitions, wheelSize = 8, initialCapacity = 4)

  private def create(module: Harbor, partitions: Int = 1, map: MapContent = content): Simulation =
    Simulation.create(
      module = module,
      seed = 5L,
      spaces = Seq(SpaceId(0), SpaceId(1)),
      settings = settings(partitions),
      maps = SortedMap(SpaceId(0) -> map)
    )
}

object SimulationMovementSpec {
  val mapSize: MapSize = MapSize(width = 40, height = 24)

  object Ground extends TileLayers {
    val terrain: TileLayer.OfInt = intLayer("harbor.terrain")
    val depth: TileLayer.OfInt = intLayer("harbor.depth")
    val level: TileLayer.OfInt = intLayer("harbor.level")
  }

  val Land: MovementLayer = MovementLayer(
    name = "harbor.land",
    kind = MovementLayer.Kind.Grid,
    classes = Vector("grass", "sand", "paved", "rock"),
    terrain = Some(Ground.terrain)
  )
  val Water: MovementLayer = MovementLayer(
    name = "harbor.water",
    kind = MovementLayer.Kind.Grid,
    classes = Vector("shallow", "deep", "dock"),
    terrain = Some(Ground.depth)
  )
  val Road: MovementLayer =
    MovementLayer(name = "harbor.road", kind = MovementLayer.Kind.Network, classes = Vector("road", "gate"))

  val content: MapContent = {
    val tiles = MapContent.rowMajor(mapSize)
    MapContent
      .generate(mapSize)(tile => (tile.x + tile.y) % 3)
      .copy(
        layers = Vector(
          ColumnState.IntValues("harbor.terrain", tiles.map(tile => (tile.x + 2 * tile.y) % 5)),
          ColumnState.IntValues("harbor.depth", tiles.map(tile => if (tile.x >= 30) (tile.x + tile.y) % 3 else 0))
        ),
        structures = Vector(
          MapContent.Structure(
            entityType = "harbor.landing",
            origin = TileCoordinate(x = 35, y = 20),
            orientation = Orientation.Rotated0,
            variant = 0,
            faction = FactionId.Empty
          )
        )
      )
  }

  final case class Observation(
    classes: Vector[Vector[Int]],
    passages: Vector[(TileCoordinate, Vector[String])],
    heights: Vector[Int],
    versions: Vector[Vector[Long]]
  )

  final class Harbor(layered: Boolean = true, automatic: Boolean = false) extends GameModule {
    private val writes: mutable.TreeMap[Long, SystemView.Commit => Unit] = mutable.TreeMap.empty

    def at(tick: Long)(write: SystemView.Commit => Unit): Unit =
      writes.update(tick, write)

    abstract class Structure(
      typeName: String,
      variant: Placement.Variant,
      orientations: Vector[Orientation],
      surfaces: Vector[Placement.Surface]
    ) extends EntityType(
          name = typeName,
          phase = Phase.Terrain,
          placement = Some(
            Placement(
              variants = Vector(if (layered) variant else variant.copy(passages = Vector.empty)),
              orientations = orientations,
              surfaces = if (layered) surfaces else Vector.empty
            )
          )
        ) {
      override def update(context: EntityContext.Update): WakeRequest = WakeRequest.Never
    }

    object Way
        extends Structure(
          typeName = "harbor.way",
          variant = Placement.Variant(Footprint.rectangle(width = 1, height = 1)),
          orientations = Vector(Orientation.Rotated0),
          surfaces = Vector(Placement.Surface(Road.name, "road"), Placement.Surface(Land.name, "paved"))
        )

    object Gate
        extends Structure(
          typeName = "harbor.gate",
          variant = Placement.Variant(Footprint.rectangle(width = 1, height = 1)),
          orientations = Vector(Orientation.Rotated0),
          surfaces = Vector(Placement.Surface(Road.name, "gate"))
        )

    object Dock
        extends Structure(
          typeName = "harbor.dock",
          variant = Placement.Variant(
            footprint = Footprint.rectangle(width = 2, height = 1),
            passages = Vector(Placement.Passage("harbor.mooring", TileOffset(1, 0)))
          ),
          orientations = Vector(Orientation.Rotated0, Orientation.Rotated90, Orientation.Rotated180, Orientation.Rotated270),
          surfaces = Vector(Placement.Surface(Land.name, "paved"), Placement.Surface(Water.name, "dock"))
        )

    object Landing
        extends Structure(
          typeName = "harbor.landing",
          variant = Placement.Variant(
            footprint = Footprint.rectangle(width = 1, height = 1),
            passages = Vector(
              Placement.Passage("harbor.steps", TileOffset(0, 0)),
              Placement.Passage("harbor.mooring", TileOffset(0, 0))
            )
          ),
          orientations = Vector(Orientation.Rotated0),
          surfaces = Vector(
            Placement.Surface(Road.name, "road"),
            Placement.Surface(Land.name, "paved"),
            Placement.Surface(Water.name, "dock")
          )
        )

    object House
        extends EntityType(
          name = "harbor.house",
          phase = Phase.Buildings,
          placement = Some(
            Placement(
              Vector(
                Placement.Variant(Footprint.rectangle(width = 1, height = 1)),
                Placement.Variant(Footprint.rectangle(width = 2, height = 1))
              )
            )
          )
        ) {
      override def update(context: EntityContext.Update): WakeRequest = {
        if (automatic && context.tick.value % 2L == 1L) context.grow(1 - context.placementOf(context.self).variant)
        WakeRequest.at(Tick(context.tick.value + 1L))
      }
    }

    object Weather extends SimulationSystem[Unit](name = "harbor.weather", stage = SystemStage.End, cadence = 1L, offset = 0L) {
      override def compute(context: SystemView.Compute): Unit = ()

      override def commit(context: SystemView.Commit, result: Unit): Unit = if (context.mapSize.isDefined) {
        writes.get(context.tick.value).foreach(_(context))
        if (automatic && context.tick.value % 2L == 1L) {
          val step = context.tick.value.toInt
          context.set(
            layer = Ground.terrain,
            tile = TileCoordinate(x = (step * 7) % mapSize.width, y = (step * 5) % mapSize.height),
            value = step % 5
          )
          context.set(
            layer = Ground.depth,
            tile = TileCoordinate(x = (step * 3 + 1) % mapSize.width, y = (step * 11 + 2) % mapSize.height),
            value = step % 3
          )
          context.setHeight(TileCoordinate(x = (step * 13 + 3) % mapSize.width, y = (step * 2 + 5) % mapSize.height), step % 3)
          context.set(layer = Ground.level, tile = TileCoordinate(x = step % mapSize.width, y = 0), value = step)
        }
      }
    }

    val Mooring: Transition = Transition(name = "harbor.mooring", from = Land.name, to = Water.name, cost = 512)
    val Steps: Transition = Transition(name = "harbor.steps", from = Road.name, to = Land.name, cost = 128)
    val Walker: CostProfile = CostProfile(
      name = "harbor.walker",
      layers = Vector(
        CostProfile.Layer(
          layer = Land.name,
          weights = Vector(CostProfile.Weight("grass", 1), CostProfile.Weight("paved", 1)),
          ramps = Vector("paved")
        ),
        CostProfile.Layer(layer = Road.name, weights = Vector(CostProfile.Weight("road", 1)))
      ),
      maxStep = 1,
      transitions = Vector(Steps.name)
    )

    override val id: ModuleId = ModuleId("harbor")
    override val apiVersion: Int = EngineApi.Version
    override val schemaVersion: Int = 1
    override val behaviorVersion: Int = 1
    override val entityTypes: Seq[EntityType] = Seq(Way, Gate, Dock, Landing, House)
    override val tileLayers: Seq[TileLayer] = Ground.layers
    override val areaEffects: Seq[AreaEffect] = Seq.empty
    override val movementLayers: Seq[MovementLayer] = if (layered) Seq(Land, Water, Road) else Seq.empty
    override val costProfiles: Seq[CostProfile] = if (layered) Seq(Walker) else Seq.empty
    override val transitions: Seq[Transition] = if (layered) Seq(Mooring, Steps) else Seq.empty
    override val pathingSettings: PathingSettings = PathingSettings.Disabled
    override val placementConditions: Seq[PlacementCondition] = Seq.empty
    override val placementHandler: PlacementHandler = PlacementHandler.Free
    override val undoSettings: UndoSettings = UndoSettings(window = 6L, depth = 4)
    override val systems: Seq[SimulationSystem[?]] = Seq(Weather)
    override val eventHandlers: Seq[EventHandler] = Seq.empty
    override val actionHandlers: Seq[ActionHandler] = Seq.empty
    override val randomPurposes: Seq[RandomPurpose] = Seq.empty
    override val migrations: Seq[ModuleMigration] = Seq.empty

    override def initialize(context: SystemView.Setup): Unit =
      context.mapSize.foreach(_ => context.setHeight(TileCoordinate(x = 33, y = 3), 5))
  }
}
