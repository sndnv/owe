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
import io.github.sndnv.owe.api.map.Distance
import io.github.sndnv.owe.api.map.Footprint
import io.github.sndnv.owe.api.map.MapSize
import io.github.sndnv.owe.api.map.Orientation
import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.api.map.TileLayer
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
import io.github.sndnv.owe.api.placement.SplitPart
import io.github.sndnv.owe.api.placement.UndoSettings
import io.github.sndnv.owe.api.random.RandomPurpose
import io.github.sndnv.owe.api.system.SimulationSystem
import io.github.sndnv.owe.api.system.SystemView
import io.github.sndnv.owe.simulation.map.MapContent
import org.scalactic.source.Position
import org.scalatest.Assertion
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.immutable.SortedMap
import scala.collection.mutable

class SimulationFootprintSpec extends AnyFlatSpec with Matchers {
  import SimulationFootprintSpec.Warren

  "A Simulation" should "grow placed entities into free tiles" in {
    val module = Warren()
    val simulation = create(module)
    val grown = house(simulation = simulation, module = module, x = 2, y = 2, residents = 2)
    val blocked = house(simulation = simulation, module = module, x = 6, y = 2, residents = 1)
    val edge = house(simulation = simulation, module = module, x = 19, y = 19, residents = 1)
    val right = house(simulation = simulation, module = module, x = 18, y = 10, residents = 1)
    val bottom = house(simulation = simulation, module = module, x = 10, y = 18, residents = 1)
    put(simulation = simulation, entityType = module.Shed, origin = TileCoordinate(x = 7, y = 2)): Unit
    module.at(0L, grown)(_.grow(2))
    module.at(0L, blocked)(_.grow(1))
    module.at(0L, edge)(_.grow(2))
    module.at(0L, right)(_.grow(1))
    module.at(0L, bottom)(_.grow(2))
    val versions = versionsOf(simulation)

    simulation.step()

    simulation.inspect(mapped) { view =>
      (
        Seq(grown, blocked, edge, right, bottom).map(view.placementOf(_).variant),
        Seq((2, 2), (3, 2), (2, 3), (3, 3)).map((x, y) => view.occupant(TileCoordinate(x = x, y = y))),
        view.effect(module.Comfort, TileCoordinate(x = 4, y = 4)),
        view.effect(module.Comfort, TileCoordinate(x = 5, y = 5)),
        view.factionCount(0, FactionId(1))
      )
    } shouldBe (Seq(2, 0, 0, 1, 2), Seq.fill(4)(grown), 1, 0, 3)
    versionsOf(simulation) shouldBe versions.zipWithIndex.map((version, chunk) => if (chunk < 3) version + 1L else version)
    consistent(simulation)
  }

  it should "expose its spaces, chunk versions and footprints" in {
    val module = Warren()
    val simulation = create(module)
    val house = this.house(simulation = simulation, module = module, x = 15, y = 2, residents = 1, variant = 2)
    val settler = simulation.inspect(unmapped) { view =>
      var found = EntityId.Empty
      view.foreach(module.Settler)(found = _)
      found
    }

    simulation.spaces shouldBe Vector(mapped, unmapped)
    simulation.spaceOf(house) shouldBe Some(mapped)
    simulation.spaceOf(settler) shouldBe Some(unmapped)
    simulation.spaceOf(EntityId.Empty) shouldBe None
    simulation.spaceOf(EntityId.fromValue(house.value + 1000L)) shouldBe None
    simulation.footprintOf(space = mapped, entity = house) shouldBe
      Vector((15, 2), (16, 2), (15, 3), (16, 3)).map((x, y) => TileCoordinate(x = x, y = y))
    (0 until mapSize.chunkCount).map(chunk => simulation.chunkVersion(space = mapped, chunk = chunk)) shouldBe
      versionsOf(simulation)
    versionsOf(simulation).count(_ > 0L) shouldBe 2
    an[IllegalStateException] should be thrownBy simulation.chunkVersion(space = unmapped, chunk = 0)
    an[IllegalStateException] should be thrownBy simulation.footprintOf(space = unmapped, entity = house)
    an[IllegalArgumentException] should be thrownBy simulation.chunkVersion(space = SpaceId(2), chunk = 0)
    an[IllegalArgumentException] should be thrownBy simulation.footprintOf(space = SpaceId(2), entity = house)
  }

  it should "merge entities into the initiator" in {
    val module = Warren()
    val simulation = create(module)
    val houses =
      Seq((2, 2, 1), (3, 2, 2), (2, 3, 3), (3, 3, 4)).map((x, y, residents) =>
        house(simulation = simulation, module = module, x = x, y = y, residents = residents)
      )
    module.at(0L, houses.head) { context =>
      context.merge(houses.tail.toVector, variant = 2) { (view, merged) =>
        merged.set(module.House.residents, houses.map(view.get(module.House.residents, _)).sum)
      }
    }
    val versions = versionsOf(simulation)

    simulation.step()

    versionsOf(simulation) shouldBe versions.updated(0, versions(0) + 1L)
    simulation.inspect(mapped) { view =>
      (
        houses.map(view.isAlive),
        view.placementOf(houses.head).variant,
        view.get(module.House.residents, houses.head),
        Seq((2, 2), (3, 2), (2, 3), (3, 3)).map((x, y) => view.occupant(TileCoordinate(x = x, y = y))),
        view.count(module.House)
      )
    } shouldBe (Seq(true, false, false, false), 2, 10, Seq.fill(4)(houses.head), 1)
    consistent(simulation)
  }

  it should "split entities into parts" in {
    val module = Warren()
    val simulation = create(module)
    val whole = house(simulation = simulation, module = module, x = 2, y = 2, residents = 8, variant = 2)
    def part(x: Int, y: Int): SplitPart =
      SplitPart(
        origin = TileCoordinate(x = x, y = y),
        variant = 0,
        wake = WakeRequest.at(Tick(1L)),
        initializer = (view, created) => created.set(module.House.residents, view.get(module.House.residents, whole) / 4)
      )
    module.at(0L, whole) { context =>
      context.split(variant = 0, Vector(part(3, 2), part(2, 3), part(3, 3))) { (view, kept) =>
        kept.set(module.House.residents, view.get(module.House.residents, whole) / 4)
      }
    }
    val versions = versionsOf(simulation)

    simulation.step()
    simulation.step()

    versionsOf(simulation) shouldBe versions.updated(0, versions(0) + 1L)
    simulation.inspect(mapped) { view =>
      val tiles = Seq((2, 2), (3, 2), (2, 3), (3, 3)).map((x, y) => view.occupant(TileCoordinate(x = x, y = y)))
      (
        tiles.head,
        tiles.distinct.size,
        tiles.map(view.placementOf(_).variant),
        tiles.map(view.get(module.House.residents, _)),
        tiles.map(view.get(module.House.seen, _))
      )
    } shouldBe (whole, 4, Seq.fill(4)(0), Seq.fill(4)(2), Seq.fill(4)(1))
    consistent(simulation)
  }

  it should "resolve conflicting changes by ID order" in {
    val module = Warren()
    val simulation = create(module)
    val houses = Seq(2, 3, 4).map(x => house(simulation = simulation, module = module, x = x, y = 2, residents = 1))
    val (first, second, third) = (houses(0), houses(1), houses(2))
    module.at(0L, first) { context =>
      context.merge(Vector(second), variant = 1)((_, _) => ())
      context.grow(2)
    }
    module.at(0L, second)(_.grow(2))
    module.at(0L, third)(_.merge(Vector(second), variant = 1)((_, _) => ()))

    simulation.step()

    simulation.inspect(mapped) { view =>
      (Seq(first, second, third).map(view.isAlive), view.placementOf(first).variant, view.placementOf(third).variant)
    } shouldBe (Seq(true, false, true), 1, 0)
    consistent(simulation)
  }

  it should "keep its caches consistent and independent of partitions while footprints change" in {
    val expected = scenario(partitions = 1)

    (2 to 4).foreach { partitions =>
      withClue(s"partitions = [$partitions]") {
        scenario(partitions) shouldBe expected
      }
    }

    val (_, _, counts) = expected
    counts.forall(_ > 3) shouldBe true
  }

  it should "reject invalid footprint change requests" in {
    def rejects(reason: String)(request: (Vector[EntityId], EntityContext.Update) => Unit)(using Position): Assertion = {
      val module = Warren()
      val simulation = create(module)
      val houses =
        Vector((2, 2), (3, 2), (4, 2)).map((x, y) => house(simulation = simulation, module = module, x = x, y = y, residents = 1))
      val shed = put(simulation = simulation, entityType = module.Shed, origin = TileCoordinate(x = 5, y = 2))
      module.at(0L, houses.head)(context => request(houses.tail :+ shed, context))
      the[IllegalArgumentException].thrownBy(simulation.step()).getMessage should include(reason)
    }
    def part(variant: Int): SplitPart =
      SplitPart(origin = TileCoordinate(x = 3, y = 2), variant = variant, wake = WakeRequest.Never, initializer = (_, _) => ())
    val variants = "Variants of entity"
    val distinct = "must merge with distinct other entities"
    val live = "cannot merge with entity"

    rejects(variants)((_, context) => context.grow(3))
    rejects(variants)((_, context) => context.grow(-1))
    rejects(distinct)((_, context) => context.merge(Vector.empty, 1)((_, _) => ()))
    rejects(distinct)((_, context) => context.merge(Vector(context.self), 1)((_, _) => ()))
    rejects(distinct)((others, context) => context.merge(Vector(others(0), others(0)), 1)((_, _) => ()))
    rejects(live)((others, context) => context.merge(Vector(others(2)), 1)((_, _) => ()))
    rejects(live)((_, context) => context.merge(Vector(EntityId(index = 40, generation = 0)), 1)((_, _) => ()))
    rejects("must split into at least one part")((_, context) => context.split(0, Vector.empty)((_, _) => ()))
    rejects(variants)((_, context) => context.split(0, Vector(part(variant = 0), part(variant = 3)))((_, _) => ()))

    val module = Warren()
    val simulation = create(module)
    module.settled = Some(_.grow(0))
    the[IllegalArgumentException].thrownBy(simulation.step()).getMessage should include("so its footprint cannot change")
  }

  private val mapped = SpaceId(0)
  private val unmapped = SpaceId(1)
  private val mapSize = MapSize(width = 20, height = 20)

  private def create(module: Warren, partitions: Int = 1): Simulation =
    Simulation.create(
      module = module,
      seed = 7L,
      spaces = Seq(mapped, unmapped),
      settings = SimulationSettings(partitions = partitions, wheelSize = 8, initialCapacity = 4),
      maps = SortedMap(mapped -> MapContent.flat(mapSize))
    )

  private def put(simulation: Simulation, entityType: EntityType, origin: TileCoordinate): EntityId =
    simulation.place(
      space = mapped,
      entityType = entityType,
      origin = origin,
      orientation = Orientation.Rotated0,
      variant = 0,
      faction = FactionId(1),
      wake = WakeRequest.Never
    )(_ => ())

  private def house(simulation: Simulation, module: Warren, x: Int, y: Int, residents: Int, variant: Int = 0): EntityId =
    simulation.place(
      space = mapped,
      entityType = module.House,
      origin = TileCoordinate(x = x, y = y),
      orientation = Orientation.Rotated0,
      variant = variant,
      faction = FactionId(1),
      wake = WakeRequest.at(Tick(0L))
    )(
      _.set(module.House.residents, residents)
    )

  private def versionsOf(simulation: Simulation): Vector[Long] =
    simulation.snapshot().spaces.flatMap(_.map).flatMap(_.versions)

  private def consistent(simulation: Simulation): Assertion =
    Simulation
      .restore(
        module = Warren(),
        state = simulation.snapshot(),
        settings = SimulationSettings(partitions = 1, wheelSize = 8, initialCapacity = 4)
      )
      .caches() shouldBe simulation.caches()

  private def scenario(partitions: Int): (SimulationState, SimulationCaches, Seq[Int]) = {
    val module = Warren(automatic = true)
    val simulation = create(module, partitions)
    for (y <- 0 until mapSize.height by 3; x <- 0 until mapSize.width by 2) {
      house(simulation = simulation, module = module, x = x, y = y, residents = x + y): Unit
    }
    (0 until 30).foreach { _ =>
      simulation.step()
      consistent(simulation)
    }
    (simulation.snapshot(), simulation.caches(), Seq(module.merges, module.splits, module.grown))
  }
}

object SimulationFootprintSpec {
  final class Warren(automatic: Boolean = false) extends GameModule {
    private val plan: mutable.TreeMap[(Long, Long), EntityContext.Update => Unit] = mutable.TreeMap.empty
    var settled: Option[EntityContext.Update => Unit] = None
    var merges: Int = 0
    var splits: Int = 0
    var grown: Int = 0

    val Comfort: AreaEffect =
      AreaEffect(name = "warren.comfort", range = 1, distance = Distance.Chebyshev, falloff = (parameters, _) => parameters(0))

    def at(tick: Long, entity: EntityId)(request: EntityContext.Update => Unit): Unit =
      plan.update((tick, entity.value), request)

    object House
        extends EntityType(
          name = "warren.house",
          phase = Phase.Buildings,
          placement = Some(
            Placement(
              Vector(
                Placement.Variant(Footprint.rectangle(width = 1, height = 1)),
                Placement.Variant(Footprint.rectangle(width = 2, height = 1)),
                Placement.Variant(Footprint.rectangle(width = 2, height = 2))
              ),
              effects = Vector(AreaEffect.Contribution("warren.comfort", Vector(1)))
            )
          )
        ) {
      val residents: Column.OfInt = intColumn("residents")
      val seen: Column.OfInt = intColumn("seen")

      override def update(context: EntityContext.Update): WakeRequest = {
        plan.get((context.tick.value, context.self.value)).foreach(_(context))
        if (automatic) evolve(context)
        context.set(seen, context.tick.value.toInt)
        WakeRequest.at(Tick(context.tick.value + 1L))
      }
    }

    object Shed
        extends EntityType(
          name = "warren.shed",
          phase = Phase.Buildings,
          placement = Some(Placement(Vector(Placement.Variant(Footprint.rectangle(width = 1, height = 1)))))
        ) {
      override def update(context: EntityContext.Update): WakeRequest = WakeRequest.Never
    }

    object Settler extends EntityType(name = "warren.settler", phase = Phase.Walkers) {
      override def update(context: EntityContext.Update): WakeRequest = {
        settled.foreach(_(context))
        WakeRequest.Never
      }
    }

    override val id: ModuleId = ModuleId("warren")
    override val apiVersion: Int = EngineApi.Version
    override val schemaVersion: Int = 1
    override val behaviorVersion: Int = 1
    override val entityTypes: Seq[EntityType] = Seq(House, Shed, Settler)
    override val tileLayers: Seq[TileLayer] = Seq.empty
    override val areaEffects: Seq[AreaEffect] = Seq(Comfort)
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

    override def initialize(context: SystemView.Setup): Unit =
      context.spawn(Settler, WakeRequest.at(Tick(0L)))(_ => ()): Unit

    private def evolve(context: EntityContext.Update): Unit = {
      val self = context.self
      val placed = context.placementOf(self)
      val origin = placed.origin
      val right = TileCoordinate(x = Math.min(origin.x + placed.area.width, 19), y = origin.y)
      val neighbour = context.occupant(right)
      val residents = context.get(House.residents)
      ((context.tick.value + self.index) % 4, placed.variant) match {
        case (0, 0) if !neighbour.isEmpty && neighbour != self && context.placementOf(neighbour).variant == 0 =>
          context.merge(Vector(neighbour), variant = 1) { (view, merged) =>
            merges += 1
            merged.set(House.residents, residents + view.get(House.residents, neighbour))
          }
        case (1, 1) =>
          context.split(
            variant = 0,
            Vector(
              SplitPart(
                origin = TileCoordinate(x = origin.x + 1, y = origin.y),
                variant = 0,
                wake = WakeRequest.at(Tick(context.tick.value + 2L)),
                initializer = (_, created) => created.set(House.residents, residents / 2)
              )
            )
          ) { (_, kept) =>
            splits += 1
            kept.set(House.residents, residents - residents / 2)
          }
        case (2, variant) if variant < 2 =>
          grown += 1
          context.grow(variant + 1)
        case (3, 2) =>
          context.split(
            variant = 0,
            Vector((1, 0), (0, 1), (1, 1)).map { (dx, dy) =>
              SplitPart(
                origin = TileCoordinate(x = origin.x + dx, y = origin.y + dy),
                variant = 0,
                wake = WakeRequest.Never,
                initializer = (_, _) => ()
              )
            }
          )((_, _) => splits += 1)
        case _ => ()
      }
    }
  }
}
