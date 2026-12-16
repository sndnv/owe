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
import io.github.sndnv.owe.api.entity.column.Column
import io.github.sndnv.owe.api.event.EventHandler
import io.github.sndnv.owe.api.input.ActionHandler
import io.github.sndnv.owe.api.input.CoreAction
import io.github.sndnv.owe.api.input.InputAction
import io.github.sndnv.owe.api.input.Outcome
import io.github.sndnv.owe.api.input.Payload
import io.github.sndnv.owe.api.input.PlayerId
import io.github.sndnv.owe.api.map.Distance
import io.github.sndnv.owe.api.map.Footprint
import io.github.sndnv.owe.api.map.MapSize
import io.github.sndnv.owe.api.map.Orientation
import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.api.map.TileLayer
import io.github.sndnv.owe.api.map.TileRectangle
import io.github.sndnv.owe.api.module.EngineApi
import io.github.sndnv.owe.api.module.GameModule
import io.github.sndnv.owe.api.module.ModuleId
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
import io.github.sndnv.owe.api.system.SystemView
import io.github.sndnv.owe.simulation.map.MapContent
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.immutable.BitSet
import scala.collection.immutable.SortedMap

class SimulationEffectsSpec extends AnyFlatSpec with Matchers {
  import SimulationEffectsSpec.Grove

  "A Simulation" should "keep area effect sums equal to a full recomputation" in {
    val module = Grove()
    val simulation = create(module)

    val outcomes = (0 until 60).flatMap { tick =>
      def input(sequence: Long, action: CoreAction): InputAction =
        InputAction(
          tick = Tick(tick.toLong),
          player = PlayerId(1),
          sequence = sequence,
          space = mapped,
          payload = Payload.Core(action)
        )
      val placements = (0 until 3).map { position =>
        val step = tick * 3 + position
        val origin = TileCoordinate(x = (step * 7 + tick) % mapSize.width, y = (step * 11) % mapSize.height)
        val action = step % 3 match {
          case 0 =>
            CoreAction.Place(
              entityType = module.Tree.name,
              origin = origin,
              orientation = Some(Orientation.fromOrdinal(step % 8))
            )
          case 1 =>
            CoreAction.Place(
              entityType = module.Mill.name,
              origin = origin,
              orientation = Some(if (step % 2 == 0) Orientation.Rotated0 else Orientation.Rotated90)
            )
          case _ => CoreAction.Place(entityType = module.Well.name, origin = origin, orientation = None)
        }
        input(position.toLong + 1L, action)
      }
      val demolitions = Option.when(tick % 4 == 3) {
        input(
          4L,
          CoreAction.Demolish(
            TileRectangle(origin = TileCoordinate(x = (tick * 5) % 18, y = (tick * 3) % 18), width = 3, height = 3)
          )
        )
      }
      val undos = Option.when(tick % 6 == 5)(input(5L, CoreAction.Undo((tick % 4 + 1).toLong)))
      val results = simulation.submit(placements ++ demolitions ++ undos).map(result => result.sequence -> result.outcome)
      verify(simulation, module)
      simulation.step()
      simulation.inspect(mapped) { view =>
        val wells = Vector.newBuilder[EntityId]
        view.foreach(module.Well)(wells += _)
        wells.result().map(view.get(module.Well.appeal, _)) shouldBe
          wells.result().map(well => view.effect(module.Appeal, view.placementOf(well).origin))
      }
      results
    }

    outcomes.count((sequence, outcome) => sequence < 4L && outcome == Outcome.Accepted) should be > 40
    outcomes.count((sequence, outcome) => sequence == 4L && outcome == Outcome.Accepted) should be > 5
    outcomes.count((sequence, outcome) => sequence == 5L && outcome == Outcome.Accepted) should be > 2
    simulation.caches().spaces.head.effects.take(3).map(_.count(_ != 0)).forall(_ > 20) shouldBe true

    val restored = Simulation.restore(module = Grove(), state = simulation.snapshot(), settings = settings)
    restored.caches() shouldBe simulation.caches()
  }

  it should "throw when placing an entity takes a sum out of the integer range" in {
    val module = Grove()
    val simulation = pressured(module)

    simulation.inspect(mapped)(view => (4 to 7).map(x => view.effect(module.Pressure, TileCoordinate(x = x, y = 5)))) shouldBe
      Seq(Int.MaxValue - 1, Int.MaxValue, Int.MaxValue, 0)
    an[ArithmeticException] should be thrownBy put(
      simulation = simulation,
      entityType = module.Spark,
      origin = TileCoordinate(x = 5, y = 6)
    )
  }

  it should "throw when removing an entity takes a sum out of the integer range" in {
    val module = Grove()
    val simulation = pressured(module)
    val demolish = CoreAction.Demolish(TileRectangle(origin = TileCoordinate(x = 4, y = 5), width = 1, height = 1))

    an[ArithmeticException] should be thrownBy simulation.submit(
      Seq(
        InputAction(tick = Tick(0L), player = PlayerId(1), sequence = 1L, space = mapped, payload = Payload.Core(demolish))
      )
    )
  }

  it should "read area effects only for registered effects on the map" in {
    val module = Grove()
    val simulation = create(module)
    val copy = module.Appeal.copy()

    simulation.inspect(mapped)(_.effect(module.Appeal, TileCoordinate(x = 19, y = 19))) shouldBe 0
    an[IllegalArgumentException] should be thrownBy simulation.inspect(mapped)(_.effect(copy, TileCoordinate(x = 0, y = 0)))
    an[IllegalArgumentException] should be thrownBy simulation.inspect(mapped)(
      _.effect(module.Appeal, TileCoordinate(x = 20, y = 0))
    )
    an[IllegalStateException] should be thrownBy simulation.inspect(unmapped)(
      _.effect(module.Appeal, TileCoordinate(x = 0, y = 0))
    )
    copy shouldBe module.Appeal
  }

  it should "reject invalid area effects" in {
    val duplicate = AreaEffect(name = "grove.appeal", range = 1, distance = Distance.Chebyshev, falloff = (_, _) => 0)

    an[IllegalArgumentException] should be thrownBy create(Grove(extra = Seq(duplicate)))
    an[IllegalArgumentException] should be thrownBy create(Grove(noise = "grove.unknown"))
  }

  private val mapped = SpaceId(0)
  private val unmapped = SpaceId(1)
  private val mapSize = MapSize(width = 20, height = 20)
  private val settings = SimulationSettings(partitions = 2, wheelSize = 8, initialCapacity = 4)

  private def create(module: Grove): Simulation =
    Simulation.create(
      module = module,
      seed = 3L,
      spaces = Seq(mapped, unmapped),
      settings = settings,
      maps = SortedMap(mapped -> MapContent.flat(mapSize))
    )

  private def put(simulation: Simulation, entityType: EntityType, origin: TileCoordinate): EntityId =
    simulation.place(
      space = mapped,
      entityType = entityType,
      origin = origin,
      orientation = Orientation.Rotated0,
      variant = 0,
      faction = FactionId.Empty,
      wake = WakeRequest.Never
    )(_ => ())

  private def pressured(module: Grove): Simulation = {
    val simulation = create(module)
    Seq((module.Sink, 4), (module.Sink, 7), (module.Tower, 5), (module.Spark, 6)).foreach { (entityType, x) =>
      put(simulation = simulation, entityType = entityType, origin = TileCoordinate(x = x, y = 5)): Unit
    }
    simulation
  }

  private def verify(simulation: Simulation, module: Grove): Unit =
    simulation.inspect(mapped) { view =>
      val sources = module.entityTypes.toVector.flatMap { entityType =>
        val found = Vector.newBuilder[EntityId]
        view.foreach(entityType)(found += _)
        found.result().map(id => (entityType, view.placementOf(id)))
      }
      module.areaEffects.foreach { effect =>
        val expected = MapContent.rowMajor(mapSize).map { tile =>
          sources.map { (entityType, placed) =>
            val placement = entityType.placement.getOrElse(fail(s"Type [${entityType.name}] is not placeable"))
            val footprint = placement.oriented(placed.variant, placed.orientation).footprint
            val tiles = footprint.tiles.toVector.map { bit =>
              TileCoordinate(x = placed.origin.x + bit % footprint.width, y = placed.origin.y + bit / footprint.width)
            }
            val reached = tile.x >= placed.area.origin.x - effect.range &&
              tile.x < placed.area.origin.x + placed.area.width + effect.range &&
              tile.y >= placed.area.origin.y - effect.range &&
              tile.y < placed.area.origin.y + placed.area.height + effect.range
            placement.effects
              .filter(_.effect == effect.name)
              .map { contribution =>
                if (reached) effect.falloff(contribution.parameters, tiles.map(effect.distance.between(_, tile)).min) else 0
              }
              .sum
          }.sum
        }
        withClue(s"effect [${effect.name}] at tick [${view.tick.value}]: ") {
          MapContent.rowMajor(mapSize).map(view.effect(effect, _)) shouldBe expected
        }
      }
    }
}

object SimulationEffectsSpec {
  final class Grove(extra: Seq[AreaEffect] = Seq.empty, noise: String = "grove.noise") extends GameModule {
    val Appeal: AreaEffect =
      AreaEffect(
        name = "grove.appeal",
        range = 3,
        distance = Distance.Chebyshev,
        falloff = (parameters, distance) => parameters(0) + parameters(1) * distance
      )
    val Noise: AreaEffect =
      AreaEffect(
        name = "grove.noise",
        range = 2,
        distance = Distance.Manhattan,
        falloff = (parameters, distance) => if (distance <= parameters(1)) parameters(0) else 0
      )
    val Shade: AreaEffect =
      AreaEffect(
        name = "grove.shade",
        range = 2,
        distance = Distance.SquaredEuclidean,
        falloff = (parameters, distance) => Math.max(0, parameters(0) - distance)
      )
    val Pressure: AreaEffect =
      AreaEffect(name = "grove.pressure", range = 1, distance = Distance.Chebyshev, falloff = (parameters, _) => parameters(0))

    abstract class Static(
      typeName: String,
      footprint: Footprint,
      orientations: Vector[Orientation],
      effects: Vector[AreaEffect.Contribution]
    ) extends EntityType(
          name = typeName,
          phase = Phase.Terrain,
          placement = Some(
            Placement(variants = Vector(Placement.Variant(footprint)), orientations = orientations, effects = effects)
          )
        ) {
      override def update(context: EntityContext.Update): WakeRequest = WakeRequest.Never
    }

    object Tree
        extends Static(
          typeName = "grove.tree",
          footprint = Footprint(width = 2, height = 2, tiles = BitSet(0, 2, 3)),
          orientations = Orientation.values.toVector,
          effects =
            Vector(AreaEffect.Contribution("grove.appeal", Vector(5, -2)), AreaEffect.Contribution("grove.shade", Vector(4)))
        )

    object Mill
        extends Static(
          typeName = "grove.mill",
          footprint = Footprint.rectangle(width = 3, height = 1),
          orientations = Vector(Orientation.Rotated0, Orientation.Rotated90),
          effects = Vector(AreaEffect.Contribution(noise, Vector(-3, 1)), AreaEffect.Contribution("grove.appeal", Vector(-1, 0)))
        )

    object Sink
        extends Static(
          typeName = "grove.sink",
          footprint = Footprint.rectangle(1, 1),
          orientations = Vector(Orientation.Rotated0),
          effects = Vector(pressure(-1))
        )

    object Tower
        extends Static(
          typeName = "grove.tower",
          footprint = Footprint.rectangle(1, 1),
          orientations = Vector(Orientation.Rotated0),
          effects = Vector(pressure(Int.MaxValue))
        )

    object Spark
        extends Static(
          typeName = "grove.spark",
          footprint = Footprint.rectangle(1, 1),
          orientations = Vector(Orientation.Rotated0),
          effects = Vector(pressure(1))
        )

    object Well
        extends EntityType(
          name = "grove.well",
          phase = Phase.Buildings,
          placement = Some(Placement(Vector(Placement.Variant(Footprint.rectangle(width = 1, height = 1)))))
        ) {
      val appeal: Column.OfInt = intColumn("appeal")

      override def update(context: EntityContext.Update): WakeRequest = {
        context.set(appeal, context.effect(Appeal, context.placementOf(context.self).origin))
        WakeRequest.at(Tick(context.tick.value + 1L))
      }
    }

    override val id: ModuleId = ModuleId("grove")
    override val apiVersion: Int = EngineApi.Version
    override val schemaVersion: Int = 1
    override val behaviorVersion: Int = 1
    override val entityTypes: Seq[EntityType] = Seq(Tree, Mill, Well, Sink, Tower, Spark)
    override val tileLayers: Seq[TileLayer] = Seq.empty
    override val areaEffects: Seq[AreaEffect] = Seq(Appeal, Noise, Shade, Pressure) ++ extra
    override val movementLayers: Seq[MovementLayer] = Seq.empty
    override val costProfiles: Seq[CostProfile] = Seq.empty
    override val transitions: Seq[Transition] = Seq.empty
    override val pathingSettings: PathingSettings = PathingSettings.Disabled
    override val placementConditions: Seq[PlacementCondition] = Seq.empty
    override val placementHandler: PlacementHandler = PlacementHandler.Free
    override val undoSettings: UndoSettings = UndoSettings(window = 5L, depth = 3)
    override val systems: Seq[SimulationSystem[?]] = Seq.empty
    override val eventHandlers: Seq[EventHandler] = Seq.empty
    override val actionHandlers: Seq[ActionHandler] = Seq.empty
    override val randomPurposes: Seq[RandomPurpose] = Seq.empty
    override val migrations: Seq[ModuleMigration] = Seq.empty

    override def initialize(context: SystemView.Setup): Unit = ()

    private def pressure(value: Int): AreaEffect.Contribution =
      AreaEffect.Contribution("grove.pressure", Vector(value))
  }
}
