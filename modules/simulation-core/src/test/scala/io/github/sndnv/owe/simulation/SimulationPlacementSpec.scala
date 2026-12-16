package io.github.sndnv.owe.simulation

import io.github.sndnv.owe.api.core.FactionId
import io.github.sndnv.owe.api.core.SpaceId
import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.effect.AreaEffect
import io.github.sndnv.owe.api.entity.EntityContext
import io.github.sndnv.owe.api.entity.EntityType
import io.github.sndnv.owe.api.entity.Phase
import io.github.sndnv.owe.api.entity.WakeRequest
import io.github.sndnv.owe.api.entity.column.Column
import io.github.sndnv.owe.api.event.EventHandler
import io.github.sndnv.owe.api.input.ActionHandler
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
import io.github.sndnv.owe.api.system.SystemView
import io.github.sndnv.owe.simulation.map.MapContent
import org.scalactic.source.Position
import org.scalatest.Assertion
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.immutable.BitSet
import scala.collection.immutable.SortedMap

class SimulationPlacementSpec extends AnyFlatSpec with Matchers {
  import SimulationPlacementSpec.Village

  "A Simulation" should "place entities between ticks" in {
    val module = Village()
    val simulation = create(module, partitions = 1)

    val hut =
      simulation.place(
        space = mapped,
        entityType = module.Hut,
        origin = TileCoordinate(x = 2, y = 2),
        orientation = Orientation.Rotated90,
        variant = 0,
        faction = FactionId(1),
        wake = WakeRequest.Never
      )(
        _.set(module.Hut.neighbours, 4)
      )

    simulation.inspect(mapped)(_.placementOf(hut).origin) shouldBe TileCoordinate(x = 2, y = 2)
    simulation.inspect(mapped)(_.get(module.Hut.neighbours, hut)) shouldBe 4
    an[IllegalArgumentException] should be thrownBy simulation.place(
      space = SpaceId(5),
      entityType = module.Hut,
      origin = TileCoordinate(x = 2, y = 2),
      orientation = Orientation.Rotated0,
      variant = 0,
      faction = FactionId(1),
      wake = WakeRequest.Never
    )(_ => ())
    an[IllegalStateException] should be thrownBy simulation.place(
      space = unmapped,
      entityType = module.Hut,
      origin = TileCoordinate(x = 2, y = 2),
      orientation = Orientation.Rotated0,
      variant = 0,
      faction = FactionId(1),
      wake = WakeRequest.Never
    )(_ => ())
  }

  it should "restore placements and rebuild their caches" in {
    val original = scenario(partitions = 2)
    val saved = original.snapshot()

    val restored = Simulation.restore(
      module = Village(),
      state = saved,
      settings = SimulationSettings(partitions = 3, wheelSize = 4, initialCapacity = 1)
    )

    restored.snapshot() shouldBe saved
    restored.caches() shouldBe original.caches()
    original.caches().spaces.map(_.space) shouldBe Vector(mapped)

    (0 until 30).foreach { _ =>
      original.step()
      restored.step()
    }

    restored.snapshot() shouldBe original.snapshot()
    restored.caches() shouldBe original.caches()
  }

  it should "produce the same results for any number of partitions" in {
    val expected = scenario(partitions = 1)

    (2 to 4).foreach { partitions =>
      val actual = scenario(partitions)
      actual.snapshot() shouldBe expected.snapshot()
      actual.caches() shouldBe expected.caches()
    }

    expected.caches().spaces.flatMap(_.index).size should be > 10
    expected
      .snapshot()
      .entityTypes
      .flatMap(_.columns)
      .collect { case ColumnState.IntValues("neighbours", values) =>
        values.sum
      }
      .sum should be > 0
  }

  it should "reject states with invalid placements" in {
    val saved = scenario(partitions = 1).snapshot()
    def withColumn(name: String)(edit: Vector[Int] => Vector[Int]): SimulationState =
      saved.copy(entityTypes = saved.entityTypes.map { entityType =>
        entityType.copy(columns = entityType.columns.map {
          case ColumnState.IntValues(`name`, values) => ColumnState.IntValues(name, edit(values))
          case other                                 => other
        })
      })
    def rejects(state: SimulationState)(using Position): Assertion =
      an[IllegalArgumentException] should be thrownBy Simulation.restore(module = Village(), state = state, settings = settings)

    rejects(withColumn("owe.origin")(_.updated(0, TileCoordinate(x = 29, y = 29).value)))
    rejects(withColumn("owe.origin")(values => values.updated(0, values(1))))
    rejects(withColumn("owe.orientation")(_.updated(0, 8)))
    rejects(withColumn("owe.variant")(_.updated(0, 1)))
    rejects(withColumn("owe.faction")(_.updated(0, -1)))
    rejects(saved.copy(spaces = saved.spaces.map(_.copy(map = None))))
  }

  private val mapped = SpaceId(0)
  private val unmapped = SpaceId(1)
  private val settings = SimulationSettings(partitions = 1, wheelSize = 8, initialCapacity = 4)

  private def create(module: Village, partitions: Int): Simulation =
    Simulation.create(
      module = module,
      seed = 3L,
      spaces = Seq(mapped, unmapped),
      settings = settings.copy(partitions = partitions),
      maps = SortedMap(mapped -> MapContent.flat(MapSize(width = 30, height = 30)))
    )

  private def scenario(partitions: Int): Simulation = {
    val module = Village()
    val simulation = create(module, partitions)
    (0 until 12).foreach { position =>
      simulation.place(
        space = mapped,
        entityType = module.Hut,
        origin = TileCoordinate(x = (position % 4) * 7, y = (position / 4) * 7 + position % 2),
        orientation = Orientation.fromOrdinal(position % 8),
        variant = 0,
        faction = FactionId(position % 3),
        wake = WakeRequest.at(Tick(0L))
      )(_ => ()): Unit
    }
    (0 until 30).foreach(_ => simulation.step())
    simulation
  }
}

object SimulationPlacementSpec {
  final class Village extends GameModule {
    val Shade: AreaEffect =
      AreaEffect(
        name = "village.shade",
        range = 2,
        distance = Distance.Manhattan,
        falloff = (parameters, distance) => parameters(0) - distance
      )

    object Hut
        extends EntityType(
          name = "village.hut",
          phase = Phase.Buildings,
          placement = Some(
            Placement(
              variants = Vector(Placement.Variant(Footprint(width = 3, height = 2, tiles = BitSet(0, 1, 2, 3)))),
              orientations = Orientation.values.toVector,
              effects = Vector(AreaEffect.Contribution("village.shade", Vector(3)))
            )
          )
        ) {
      val neighbours: Column.OfInt = intColumn("neighbours")

      override def update(context: EntityContext.Update): WakeRequest = {
        val area = context.placementOf(context.self).area
        val x = Math.max(0, area.origin.x - 4)
        val y = Math.max(0, area.origin.y - 4)
        val around = TileRectangle(
          origin = TileCoordinate(x = x, y = y),
          width = area.origin.x + area.width + 4 - x,
          height = area.origin.y + area.height + 4 - y
        )
        var found = 0
        context.foreach(Hut, around)(id => if (id != context.self) found += 1)
        val factions = context.mapSize.fold(0)(size => (0 until size.chunkCount).map(context.factionCount(_, FactionId(1))).sum)
        context.set(neighbours, context.get(neighbours) + found + factions)
        if (context.tick.value >= 10L && context.self.index % 4 == 0 && context.occupant(area.origin) == context.self) {
          context.despawn()
          WakeRequest.Never
        } else WakeRequest.at(Tick(context.tick.value + 1L + context.self.index % 3))
      }
    }

    override val id: ModuleId = ModuleId("village")
    override val apiVersion: Int = EngineApi.Version
    override val schemaVersion: Int = 1
    override val behaviorVersion: Int = 1
    override val entityTypes: Seq[EntityType] = Seq(Hut)
    override val tileLayers: Seq[TileLayer] = Seq.empty
    override val areaEffects: Seq[AreaEffect] = Seq(Shade)
    override val movementLayers: Seq[MovementLayer] = Seq.empty
    override val costProfiles: Seq[CostProfile] = Seq.empty
    override val transitions: Seq[Transition] = Seq.empty
    override val pathingSettings: PathingSettings = PathingSettings.Disabled
    override val placementConditions: Seq[PlacementCondition] = Seq.empty
    override val placementHandler: PlacementHandler = PlacementHandler.Free
    override val undoSettings: UndoSettings = UndoSettings.Disabled
    override val systems: Seq[SimulationSystem[?]] = Seq.empty
    override val eventHandlers: Seq[EventHandler] = Seq.empty
    override val actionHandlers: Seq[ActionHandler] = Seq.empty
    override val randomPurposes: Seq[RandomPurpose] = Seq.empty
    override val migrations: Seq[ModuleMigration] = Seq.empty

    override def initialize(context: SystemView.Setup): Unit = ()
  }
}
