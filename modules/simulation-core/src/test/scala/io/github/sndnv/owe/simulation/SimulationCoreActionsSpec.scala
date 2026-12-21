package io.github.sndnv.owe.simulation

import io.github.sndnv.owe.api.core.FactionId
import io.github.sndnv.owe.api.core.SpaceId
import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.effect.AreaEffect
import io.github.sndnv.owe.api.entity.EntityContext
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.entity.EntityType
import io.github.sndnv.owe.api.entity.Phase
import io.github.sndnv.owe.api.entity.SpawnContext
import io.github.sndnv.owe.api.entity.WakeRequest
import io.github.sndnv.owe.api.entity.column.Column
import io.github.sndnv.owe.api.event.EventHandler
import io.github.sndnv.owe.api.input.ActionHandler
import io.github.sndnv.owe.api.input.CoreAction
import io.github.sndnv.owe.api.input.InputAction
import io.github.sndnv.owe.api.input.Outcome
import io.github.sndnv.owe.api.input.Payload
import io.github.sndnv.owe.api.input.PlayerId
import io.github.sndnv.owe.api.input.Rejection
import io.github.sndnv.owe.api.input.Routing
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
import io.github.sndnv.owe.api.module.migration.EntityTypeState
import io.github.sndnv.owe.api.module.migration.ModuleMigration
import io.github.sndnv.owe.api.movement.CostProfile
import io.github.sndnv.owe.api.movement.MovementLayer
import io.github.sndnv.owe.api.movement.PathingSettings
import io.github.sndnv.owe.api.movement.Transition
import io.github.sndnv.owe.api.placement.Candidate
import io.github.sndnv.owe.api.placement.Condition
import io.github.sndnv.owe.api.placement.DemolitionPlan
import io.github.sndnv.owe.api.placement.Placement
import io.github.sndnv.owe.api.placement.PlacementCondition
import io.github.sndnv.owe.api.placement.PlacementHandler
import io.github.sndnv.owe.api.placement.PlacementPlan
import io.github.sndnv.owe.api.placement.ProbeResult
import io.github.sndnv.owe.api.placement.UndoPlan
import io.github.sndnv.owe.api.placement.UndoSettings
import io.github.sndnv.owe.api.random.RandomPurpose
import io.github.sndnv.owe.api.system.SimulationSystem
import io.github.sndnv.owe.api.system.SystemView
import io.github.sndnv.owe.api.text.TextRef
import io.github.sndnv.owe.simulation.map.MapContent
import org.scalactic.source.Position
import org.scalatest.Assertion
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.immutable.SortedMap
import scala.collection.mutable

class SimulationCoreActionsSpec extends AnyFlatSpec with Matchers {
  import SimulationCoreActionsSpec.Hamlet
  import SimulationCoreActionsSpec.Refused

  "A Simulation" should "place entities through inputs" in {
    val module = Hamlet()
    val simulation = create(module)

    submit(
      simulation,
      place(sequence = 1L, entityType = module.Road, x = 3, y = 3, orientation = Some(Orientation.Rotated0)),
      place(sequence = 2L, entityType = module.House, x = 4, y = 3)
    ) shouldBe List(Outcome.Accepted, Outcome.Accepted)

    val (road, house) =
      simulation.inspect(mapped)(view =>
        (view.occupant(TileCoordinate(x = 3, y = 3)), view.occupant(TileCoordinate(x = 5, y = 3)))
      )
    simulation.inspect(mapped)(_.placementOf(house).orientation) shouldBe Orientation.Rotated0
    simulation.inspect(mapped)(_.get(module.House.residents, house)) shouldBe 3
    module.trace.toList shouldBe List(
      "setup 0 0 0",
      "setup 1 0 0",
      s"validate hamlet.road ${TileCoordinate(x = 3, y = 3)} Rotated0 skipped []",
      s"placed hamlet.road 5 ${road.index}",
      s"validate hamlet.house ${TileCoordinate(x = 4, y = 3)} Rotated0 skipped []",
      s"placed hamlet.house 5 ${house.index}"
    )

    simulation.step()

    module.trace.toList.last shouldBe s"update 0 ${house.index} 3 1"
  }

  it should "choose the first valid orientation for automatic placements" in {
    val module = Hamlet()
    val simulation = create(module)

    submit(
      simulation,
      place(sequence = 1L, entityType = module.Road, x = 3, y = 3),
      place(sequence = 2L, entityType = module.Road, x = 5, y = 3),
      place(sequence = 3L, entityType = module.House, x = 4, y = 3),
      place(sequence = 4L, entityType = module.Road, x = 9, y = 19),
      place(sequence = 5L, entityType = module.House, x = 8, y = 19)
    ) shouldBe List(
      Outcome.Accepted,
      Outcome.Accepted,
      Outcome.Accepted,
      Outcome.Accepted,
      Outcome.Rejected(Rejection.Engine.PlacementBlocked("free"))
    )
    simulation.inspect(mapped)(view => view.placementOf(view.occupant(TileCoordinate(x = 4, y = 4))).orientation) shouldBe
      Orientation.Rotated90
  }

  it should "reject placements it cannot make" in {
    val module = Hamlet()
    val simulation = create(module)
    submit(simulation, place(sequence = 1L, entityType = module.Road, x = 12, y = 5)): Unit

    submit(
      simulation,
      InputAction(
        tick = Tick(0L),
        player = player,
        sequence = 2L,
        space = mapped,
        payload = Payload.Core(
          CoreAction.Place(entityType = "hamlet.unknown", origin = TileCoordinate(x = 1, y = 1), orientation = None)
        )
      ),
      place(sequence = 3L, entityType = module.Settler, x = 1, y = 1),
      place(sequence = 4L, entityType = module.Road, x = 1, y = 1, space = unmapped),
      place(sequence = 5L, entityType = module.Road, x = 1, y = 1, space = SpaceId(5)),
      place(sequence = 6L, entityType = module.House, x = 11, y = 5, orientation = Some(Orientation.Rotated180)),
      place(sequence = 7L, entityType = module.Road, x = 12, y = 5),
      place(sequence = 8L, entityType = module.Road, x = 19, y = 20 - 1, orientation = Some(Orientation.Rotated0)),
      place(sequence = 9L, entityType = module.House, x = 19, y = 5, orientation = Some(Orientation.Rotated0)),
      place(sequence = 10L, entityType = module.House, x = 1, y = 1, orientation = Some(Orientation.Rotated0)),
      place(sequence = 11L, entityType = module.House, x = 13, y = 5)
    ) shouldBe List(
      Outcome.Rejected(Rejection.Engine.UnknownEntityType),
      Outcome.Rejected(Rejection.Engine.NotPlaceable),
      Outcome.Rejected(Rejection.Engine.NoMap),
      Outcome.Rejected(Rejection.Engine.UnknownSpace),
      Outcome.Rejected(Rejection.Engine.OrientationNotAllowed),
      Outcome.Rejected(Rejection.Engine.PlacementBlocked("free")),
      Outcome.Accepted,
      Outcome.Rejected(Rejection.Engine.PlacementBlocked("in-bounds")),
      Outcome.Rejected(Rejection.Engine.PlacementBlocked("road-access")),
      Outcome.Rejected(Refused("expensive"))
    )
    simulation.inspect(mapped)(view => module.entityTypes.map(view.count)) shouldBe Seq(2, 0, 0, 0, 0, 0, 0)
  }

  it should "demolish placed entities in an area" in {
    val module = Hamlet()
    val simulation = create(module)
    submit(
      simulation,
      place(sequence = 1L, entityType = module.Road, x = 3, y = 3),
      place(sequence = 2L, entityType = module.Road, x = 3, y = 4),
      place(sequence = 3L, entityType = module.Road, x = 3, y = 5),
      place(sequence = 4L, entityType = module.House, x = 4, y = 3, orientation = Some(Orientation.Rotated0))
    ): Unit
    val placed = simulation.inspect(mapped) { view =>
      Seq(TileCoordinate(x = 3, y = 3), TileCoordinate(x = 3, y = 4), TileCoordinate(x = 3, y = 5), TileCoordinate(x = 4, y = 3))
        .map(view.occupant)
    }

    submit(simulation, demolish(sequence = 5L, x = 3, y = 3, width = 2, height = 2)) shouldBe List(Outcome.Accepted)

    module.trace.toList.last shouldBe s"demolished 2 ${Vector(placed(0), placed(1), placed(3)).map(id => s"${id.index}:true")}"
    simulation.inspect(mapped) { view =>
      (placed.map(view.isAlive), view.occupant(TileCoordinate(x = 4, y = 3)), view.occupant(TileCoordinate(x = 3, y = 5)))
    } shouldBe (Seq(false, false, true, false), EntityId.Empty, placed(2))
  }

  it should "reject demolitions it cannot make" in {
    val module = Hamlet()
    val simulation = create(module)
    submit(simulation, place(sequence = 1L, entityType = module.Road, x = 19, y = 19)): Unit

    submit(
      simulation,
      demolish(sequence = 2L, x = 0, y = 0, width = 1, height = 1, space = unmapped),
      demolish(sequence = 3L, x = 0, y = 0, width = 1, height = 1, space = SpaceId(5)),
      demolish(sequence = 4L, x = 15, y = 15, width = 2, height = 2),
      demolish(sequence = 5L, x = 18, y = 18, width = 2, height = 2)
    ) shouldBe List(
      Outcome.Rejected(Rejection.Engine.NoMap),
      Outcome.Rejected(Rejection.Engine.UnknownSpace),
      Outcome.Rejected(Rejection.Engine.NothingToDemolish),
      Outcome.Rejected(Refused("protected"))
    )
    simulation.inspect(mapped)(_.occupant(TileCoordinate(x = 19, y = 19))) should not be EntityId.Empty
  }

  it should "let later inputs of a batch use the tiles of demolished entities" in {
    val module = Hamlet()
    val simulation = create(module)
    submit(simulation, place(sequence = 1L, entityType = module.Road, x = 3, y = 5)): Unit

    submit(
      simulation,
      place(sequence = 3L, entityType = module.Road, x = 3, y = 5),
      demolish(sequence = 2L, x = 3, y = 5, width = 1, height = 1)
    ) shouldBe List(Outcome.Accepted, Outcome.Accepted)
    submit(simulation, place(sequence = 3L, entityType = module.Road, x = 3, y = 5)) shouldBe
      List(Outcome.Rejected(Rejection.Engine.DuplicateInput))
  }

  it should "skip entities that were already demolished when applying deaths" in {
    val module = Hamlet(despawnFirst = true)
    val simulation = create(module)
    submit(
      simulation,
      place(sequence = 1L, entityType = module.Road, x = 3, y = 3),
      place(sequence = 2L, entityType = module.Road, x = 3, y = 4)
    ): Unit

    submit(simulation, demolish(sequence = 3L, x = 3, y = 3, width = 1, height = 2)) shouldBe List(Outcome.Accepted)
    simulation.step()

    simulation.inspect(mapped)(_.count(module.Road)) shouldBe 0
  }

  it should "place the structures of maps before running the module's setup" in {
    val module = Hamlet()
    val structures = Vector(
      MapContent.Structure(
        entityType = "hamlet.road",
        origin = TileCoordinate(x = 3, y = 3),
        orientation = Orientation.Rotated0,
        variant = 0,
        faction = FactionId.Empty
      ),
      MapContent.Structure(
        entityType = "hamlet.house",
        origin = TileCoordinate(x = 4, y = 3),
        orientation = Orientation.Rotated90,
        variant = 0,
        faction = FactionId(2)
      )
    )

    val simulation = create(module, structures = structures)

    module.trace.toList shouldBe List("setup 0 1 1", "setup 1 0 0")
    simulation.inspect(mapped) { view =>
      val house = view.occupant(TileCoordinate(x = 4, y = 4))
      (view.placementOf(house).faction, view.get(module.House.residents, house))
    } shouldBe (FactionId(2), 3)

    an[IllegalArgumentException] should be thrownBy create(Hamlet(), structures = structures.drop(1))
    an[IllegalArgumentException] should be thrownBy create(Hamlet(), structures = structures ++ structures.take(1))
    an[IllegalArgumentException] should be thrownBy create(
      Hamlet(),
      structures = Vector(
        MapContent.Structure(
          entityType = "hamlet.unknown",
          origin = TileCoordinate(x = 3, y = 3),
          orientation = Orientation.Rotated0,
          variant = 0,
          faction = FactionId.Empty
        )
      )
    )
    an[IllegalArgumentException] should be thrownBy create(
      Hamlet(),
      structures = Vector(
        MapContent.Structure(
          entityType = "hamlet.settler",
          origin = TileCoordinate(x = 3, y = 3),
          orientation = Orientation.Rotated0,
          variant = 0,
          faction = FactionId.Empty
        )
      )
    )
  }

  it should "place lines of entities, skipping blocked tiles" in {
    val module = Hamlet()
    val simulation = create(module)
    submit(simulation, place(sequence = 1L, entityType = module.Road, x = 5, y = 2)): Unit
    module.trace.clear()

    submit(simulation, line(sequence = 2L, entityType = module.Road, from = (2, 2), to = (8, 2))) shouldBe
      List(Outcome.Partial(Vector(TileCoordinate(x = 5, y = 2))))

    simulation.inspect(mapped)(view => (2 to 8).map(x => view.occupant(TileCoordinate(x = x, y = 2)).isEmpty)) shouldBe
      Seq.fill(7)(false)
    module.trace.toList.map(_.split(" ").take(2).mkString(" ")) shouldBe List("validate hamlet.road", "placed hamlet.road")
    module.trace.head should endWith(s"skipped [${TileCoordinate(x = 5, y = 2)}]")
    module.trace.last.split(" ").drop(3).length shouldBe 6
  }

  it should "follow L-shaped routes and ignore route tiles outside of the map" in {
    val module = Hamlet()
    val simulation = create(module)

    submit(
      simulation,
      line(sequence = 1L, entityType = module.Road, from = (2, 2), to = (4, 5), routing = Routing.LShape),
      line(sequence = 2L, entityType = module.Road, from = (17, 9), to = (25, 9))
    ) shouldBe List(Outcome.Accepted, Outcome.Accepted)

    simulation.inspect(mapped) { view =>
      Seq((2, 2), (3, 2), (4, 2), (4, 3), (4, 4), (4, 5), (17, 9), (18, 9), (19, 9)).map((x, y) =>
        view.occupant(TileCoordinate(x = x, y = y)).isEmpty
      )
    } shouldBe Seq.fill(9)(false)
    simulation.inspect(mapped)(_.count(module.Road)) shouldBe 9
  }

  it should "reject plans with blocked tiles for types that do not accept partial placements" in {
    val module = Hamlet()
    val simulation = create(module)
    submit(simulation, place(sequence = 1L, entityType = module.Wall, x = 5, y = 2)): Unit
    val caches = simulation.caches()
    module.trace.clear()

    submit(simulation, line(sequence = 2L, entityType = module.Wall, from = (2, 2), to = (8, 2))) shouldBe List(
      Outcome.Rejected(Rejection.Engine.PlacementBlocked("free"))
    )

    simulation.caches() shouldBe caches
    simulation.inspect(mapped)(_.count(module.Wall)) shouldBe 1
    module.trace shouldBe empty
    submit(simulation, line(sequence = 3L, entityType = module.Wall, from = (2, 3), to = (8, 3))) shouldBe
      List(Outcome.Accepted)
  }

  it should "find shortest routes for pathfinding lines, around blocked tiles and through tiles of the same type" in {
    val module = Hamlet()
    val simulation = create(module)
    submit(
      simulation,
      line(sequence = 1L, entityType = module.Road, from = (5, 4), to = (6, 4)),
      line(sequence = 2L, entityType = module.Wall, from = (8, 0), to = (8, 5))
    ) shouldBe List(Outcome.Accepted, Outcome.Accepted)
    module.trace.clear()

    submit(
      simulation,
      line(sequence = 3L, entityType = module.Road, from = (2, 4), to = (10, 4), routing = Routing.Pathfind)
    ) shouldBe List(Outcome.Accepted)

    val route = Seq((2, 4), (3, 4), (4, 4), (5, 4), (6, 4), (7, 4), (7, 5), (7, 6), (8, 6), (9, 6), (10, 6), (10, 5), (10, 4))
    simulation.inspect(mapped)(view =>
      route.map((x, y) => view.typeOf(view.occupant(TileCoordinate(x = x, y = y))).name).distinct
    ) shouldBe Seq(module.Road.name)
    simulation.inspect(mapped)(_.count(module.Road)) shouldBe 13
    module.trace.head should endWith("skipped []")
    module.trace.last.split(" ").drop(3).length shouldBe 11
  }

  it should "reject pathfinding lines without a route, or with only tiles that already hold the type" in {
    val module = Hamlet()
    val simulation = create(module)
    submit(
      simulation,
      line(sequence = 1L, entityType = module.Road, from = (2, 4), to = (5, 4)),
      line(sequence = 2L, entityType = module.Wall, from = (8, 0), to = (8, 19))
    ) shouldBe List(Outcome.Accepted, Outcome.Accepted)
    val caches = simulation.caches()

    submit(
      simulation,
      line(sequence = 3L, entityType = module.Road, from = (2, 4), to = (12, 4), routing = Routing.Pathfind),
      line(sequence = 4L, entityType = module.Road, from = (2, 2), to = (8, 2), routing = Routing.Pathfind),
      line(sequence = 5L, entityType = module.Road, from = (2, 2), to = (25, 2), routing = Routing.Pathfind),
      line(sequence = 6L, entityType = module.Road, from = (25, 2), to = (2, 2), routing = Routing.Pathfind),
      line(sequence = 7L, entityType = module.Road, from = (2, 4), to = (5, 4), routing = Routing.Pathfind),
      line(sequence = 8L, entityType = module.Road, from = (3, 4), to = (3, 4), routing = Routing.Pathfind)
    ) shouldBe List.fill(4)(Outcome.Rejected(Rejection.Engine.NoRoute)) ++
      List.fill(2)(Outcome.Rejected(Rejection.Engine.NothingToPlace))

    simulation.caches() shouldBe caches
  }

  it should "route pathfinding lines over tiles where any allowed orientation fits" in {
    val module = Hamlet()
    val simulation = create(module)
    submit(
      simulation,
      place(sequence = 1L, entityType = module.Road, x = 1, y = 12),
      place(sequence = 2L, entityType = module.Wall, x = 3, y = 12)
    ) shouldBe List(Outcome.Accepted, Outcome.Accepted)

    submit(
      simulation,
      line(sequence = 3L, entityType = module.House, from = (2, 12), to = (2, 12), routing = Routing.Pathfind)
    ) shouldBe List(Outcome.Accepted)

    simulation.inspect(mapped)(view => view.placementOf(view.occupant(TileCoordinate(x = 2, y = 12))).orientation) shouldBe
      Orientation.Rotated90
  }

  it should "check the module's conditions on pathfinding routes, skipping or rejecting the tiles that fail them" in {
    val module = Hamlet()
    val simulation = create(module)
    submit(simulation, line(sequence = 1L, entityType = module.Road, from = (3, 8), to = (4, 8))) shouldBe List(Outcome.Accepted)

    submit(
      simulation,
      line(sequence = 2L, entityType = module.Fence, from = (2, 9), to = (6, 9), routing = Routing.Pathfind),
      line(sequence = 3L, entityType = module.Hedge, from = (2, 9), to = (6, 9), routing = Routing.Pathfind)
    ) shouldBe List(
      Outcome.Rejected(Rejection.Engine.PlacementBlocked("road-access")),
      Outcome.Partial(Vector(TileCoordinate(x = 6, y = 9)))
    )

    simulation.inspect(mapped)(view => (2 to 6).map(x => view.occupant(TileCoordinate(x = x, y = 9)).isEmpty)) shouldBe
      Seq(false, false, false, false, true)
    simulation.inspect(mapped)(view => (view.count(module.Fence), view.count(module.Hedge))) shouldBe (0, 4)
  }

  it should "fill areas, skipping blocked tiles" in {
    val module = Hamlet()
    val simulation = create(module)
    submit(simulation, place(sequence = 1L, entityType = module.Road, x = 3, y = 3)): Unit

    submit(simulation, area(sequence = 2L, entityType = module.Road, x = 2, y = 2, width = 3, height = 3)) shouldBe
      List(Outcome.Partial(Vector(TileCoordinate(x = 3, y = 3))))

    simulation.inspect(mapped)(_.count(module.Road)) shouldBe 9
  }

  it should "only fill the parts of areas that are on the map" in {
    val module = Hamlet()
    val simulation = create(module)

    submit(
      simulation,
      area(sequence = 1L, entityType = module.Road, x = 18, y = 2, width = 4, height = 2),
      area(sequence = 2L, entityType = module.Road, x = 2, y = 18, width = 2, height = 4)
    ) shouldBe List(Outcome.Accepted, Outcome.Accepted)

    simulation.inspect(mapped)(_.count(module.Road)) shouldBe 8
  }

  it should "pack larger footprints inside areas" in {
    val module = Hamlet()
    val simulation = create(module)

    submit(simulation, area(sequence = 1L, entityType = module.Plaza, x = 2, y = 2, width = 5, height = 5)) shouldBe
      List(Outcome.Accepted)

    simulation.inspect(mapped) { view =>
      (
        Seq((2, 2), (4, 2), (2, 4), (4, 4)).map((x, y) => view.placementOf(view.occupant(TileCoordinate(x = x, y = y))).origin),
        (0 until 20).map(y => view.occupant(TileCoordinate(x = 6, y = y))).forall(_.isEmpty),
        (0 until 20).map(x => view.occupant(TileCoordinate(x = x, y = 6))).forall(_.isEmpty)
      )
    } shouldBe (Seq((2, 2), (4, 2), (2, 4), (4, 4)).map((x, y) => TileCoordinate(x = x, y = y)), true, true)
    simulation.inspect(mapped)(_.count(module.Plaza)) shouldBe 4
  }

  it should "reject lines and areas that have nothing to place" in {
    val module = Hamlet()
    val simulation = create(module)

    submit(
      simulation,
      area(sequence = 1L, entityType = module.Road, x = 25, y = 25, width = 3, height = 3),
      line(sequence = 2L, entityType = module.Road, from = (22, 2), to = (28, 2)),
      area(sequence = 3L, entityType = module.Plaza, x = 2, y = 2, width = 1, height = 1),
      line(sequence = 4L, entityType = module.House, from = (10, 10), to = (12, 10)),
      area(sequence = 5L, entityType = module.Settler, x = 2, y = 2, width = 2, height = 2),
      line(sequence = 6L, entityType = module.Road, from = (2, 2), to = (5, 2)).copy(space = unmapped)
    ) shouldBe List(
      Outcome.Rejected(Rejection.Engine.NothingToPlace),
      Outcome.Rejected(Rejection.Engine.NothingToPlace),
      Outcome.Rejected(Rejection.Engine.NothingToPlace),
      Outcome.Rejected(Rejection.Engine.PlacementBlocked("road-access")),
      Outcome.Rejected(Rejection.Engine.NotPlaceable),
      Outcome.Rejected(Rejection.Engine.NoMap)
    )
  }

  it should "leave the state unchanged when the module rejects a plan" in {
    val module = Hamlet()
    val simulation = create(module)
    val caches = simulation.caches()

    submit(simulation, line(sequence = 1L, entityType = module.Road, from = (11, 4), to = (15, 4))) shouldBe
      List(Outcome.Rejected(Refused("expensive")))

    simulation.caches() shouldBe caches
    simulation.inspect(mapped)(_.count(module.Road)) shouldBe 0
  }

  it should "produce the same results for any number of partitions" in {
    val expected = scenario(partitions = 1)

    (2 to 4).foreach { partitions =>
      withClue(s"partitions = [$partitions]") {
        scenario(partitions) shouldBe expected
      }
    }

    val (outcomes, _, caches) = expected
    outcomes.count(_ == Outcome.Accepted) should be > 20
    outcomes.count(_ != Outcome.Accepted) should be > 10
    caches.spaces.flatMap(_.index).size should be > 10
  }

  it should "probe placements and demolitions without changing the state" in {
    val module = Hamlet()
    val simulation = create(module)
    submit(
      simulation,
      place(sequence = 1L, entityType = module.Road, x = 3, y = 3),
      place(sequence = 2L, entityType = module.Road, x = 5, y = 2)
    ): Unit
    simulation.step()
    val road = simulation.inspect(mapped)(_.occupant(TileCoordinate(x = 3, y = 3)))
    val state = simulation.snapshot()
    val caches = simulation.caches()
    module.trace.clear()

    probe(simulation, place(sequence = 3L, entityType = module.House, x = 4, y = 3)) shouldBe ProbeResult.Placing(
      plan = PlacementPlan(
        player = player,
        entityType = module.House,
        placements = Vector(candidate(entityType = module.House, x = 4, y = 3)),
        skipped = Vector.empty
      ),
      price = 5L,
      reasons = SortedMap.empty
    )
    probe(simulation, line(sequence = 4L, entityType = module.Road, from = (2, 2), to = (8, 2))) shouldBe ProbeResult.Placing(
      plan = PlacementPlan(
        player = player,
        entityType = module.Road,
        placements = Vector(2, 3, 4, 6, 7, 8).map(x => candidate(entityType = module.Road, x = x, y = 2)),
        skipped = Vector(TileCoordinate(x = 5, y = 2))
      ),
      price = 5L,
      reasons = SortedMap(TileCoordinate(x = 5, y = 2) -> "free")
    )
    probe(simulation, demolish(sequence = 5L, x = 3, y = 3, width = 1, height = 1)) shouldBe ProbeResult.Demolishing(
      DemolitionPlan(
        player = player,
        area = TileRectangle(origin = TileCoordinate(x = 3, y = 3), width = 1, height = 1),
        entities = Vector(road)
      ),
      price = 2L
    )

    simulation.snapshot() shouldBe state
    simulation.caches() shouldBe caches
    module.trace.toList.map(_.split(" ").take(2).mkString(" ")) shouldBe List("validate hamlet.house", "validate hamlet.road")
  }

  it should "probe the rejections that applying the actions would return" in {
    val module = Hamlet()
    val simulation = create(module)
    submit(
      simulation,
      place(sequence = 1L, entityType = module.Road, x = 12, y = 5),
      place(sequence = 2L, entityType = module.Wall, x = 5, y = 2),
      place(sequence = 3L, entityType = module.Road, x = 19, y = 19)
    ): Unit
    simulation.step()
    val state = simulation.snapshot()

    Seq(
      InputAction(
        tick = Tick(1L),
        player = player,
        sequence = 4L,
        space = mapped,
        payload = Payload.Core(
          CoreAction.Place(entityType = "hamlet.unknown", origin = TileCoordinate(x = 1, y = 1), orientation = None)
        )
      ),
      place(sequence = 5L, entityType = module.Settler, x = 1, y = 1),
      place(sequence = 6L, entityType = module.Road, x = 1, y = 1, space = unmapped),
      place(sequence = 7L, entityType = module.Road, x = 1, y = 1, space = SpaceId(5)),
      place(sequence = 8L, entityType = module.House, x = 11, y = 5, orientation = Some(Orientation.Rotated180)),
      place(sequence = 9L, entityType = module.House, x = 1, y = 1, orientation = Some(Orientation.Rotated0)),
      line(sequence = 10L, entityType = module.Wall, from = (2, 2), to = (8, 2)),
      line(sequence = 11L, entityType = module.Road, from = (11, 4), to = (15, 4)),
      area(sequence = 12L, entityType = module.Road, x = 25, y = 25, width = 3, height = 3),
      demolish(sequence = 13L, x = 0, y = 0, width = 1, height = 1, space = unmapped),
      demolish(sequence = 14L, x = 15, y = 15, width = 2, height = 2),
      demolish(sequence = 15L, x = 18, y = 18, width = 2, height = 2)
    ).map(probe(simulation, _)) shouldBe Seq(
      ProbeResult.Rejected(Rejection.Engine.UnknownEntityType),
      ProbeResult.Rejected(Rejection.Engine.NotPlaceable),
      ProbeResult.Rejected(Rejection.Engine.NoMap),
      ProbeResult.Rejected(Rejection.Engine.UnknownSpace),
      ProbeResult.Rejected(Rejection.Engine.OrientationNotAllowed),
      ProbeResult.Rejected(Rejection.Engine.PlacementBlocked("road-access")),
      ProbeResult.Rejected(Rejection.Engine.PlacementBlocked("free")),
      ProbeResult.Rejected(Refused("expensive")),
      ProbeResult.Rejected(Rejection.Engine.NothingToPlace),
      ProbeResult.Rejected(Rejection.Engine.NoMap),
      ProbeResult.Rejected(Rejection.Engine.NothingToDemolish),
      ProbeResult.Rejected(Refused("protected"))
    )
    simulation.snapshot() shouldBe state
  }

  it should "probe the same outcomes that applying the actions produces" in {
    scenario(partitions = 1, probing = true) shouldBe scenario(partitions = 1)
  }

  it should "undo placements" in {
    val module = Hamlet()
    val simulation = create(module)
    val caches = simulation.caches()
    submit(simulation, line(sequence = 1L, entityType = module.Road, from = (2, 2), to = (4, 2))): Unit
    val roads = simulation.inspect(mapped)(view => (2 to 4).map(x => view.occupant(TileCoordinate(x = x, y = 2))).toVector)
    module.trace.clear()

    submit(simulation, undo(2L, target = 1L)) shouldBe List(Outcome.Accepted)

    simulation.caches() shouldBe caches
    simulation.inspect(mapped)(view => roads.map(view.isAlive)) shouldBe Vector(false, false, false)
    module.trace.toList shouldBe List(
      s"check undo 1 0 5 ${roads.map(_.index)} ",
      s"undone 1 -5 ${roads.map(id => s"${id.index}:true")} Vector()"
    )
    simulation.step()
    simulation.snapshot().spaces.map(_.undo) shouldBe Vector(Vector.empty, Vector.empty)
  }

  it should "undo demolitions, restoring all column values with new IDs" in {
    val module = Hamlet()
    val simulation = create(module)
    submit(
      simulation,
      place(sequence = 1L, entityType = module.Road, x = 3, y = 3),
      place(sequence = 2L, entityType = module.House, x = 4, y = 3, orientation = Some(Orientation.Rotated0))
    ): Unit
    simulation.step()
    simulation.step()
    val before = simulation.snapshot()
    module.trace.clear()

    submit(
      simulation,
      demolish(sequence = 1L, x = 3, y = 3, width = 3, height = 1, tick = 2L),
      undo(sequence = 2L, target = 1L, tick = 2L)
    ) shouldBe List(Outcome.Accepted, Outcome.Accepted)
    simulation.step()

    val after = simulation.snapshot()
    after.entityTypes.map(_.columns) shouldBe before.entityTypes.map(_.columns)
    after.entityTypes.map(_.entities.size) shouldBe before.entityTypes.map(_.entities.size)
    after.entityTypes.flatMap(_.entities).intersect(before.entityTypes.flatMap(_.entities)) shouldBe empty
    val restored = after.entityTypes.flatMap(_.entities)
    module.trace.toList shouldBe List(
      s"demolished 2 ${before.entityTypes.flatMap(_.entities).map(id => s"${id.index}:true")}",
      s"check undo 1 2 2 Vector() hamlet.road ${TileCoordinate(x = 3, y = 3)} Rotated0, hamlet.house ${TileCoordinate(x = 4, y = 3)} Rotated0",
      s"undone 1 -2 Vector() ${restored.map(id => s"${id.index}:true")}",
      s"update 2 ${restored(1).index} 3 1"
    )
    simulation.inspect(mapped)(view =>
      (view.occupant(TileCoordinate(x = 3, y = 3)), view.occupant(TileCoordinate(x = 5, y = 3)))
    ) shouldBe
      (restored(0), restored(1))
  }

  it should "reject undos it cannot make" in {
    val module = Hamlet()
    val simulation = create(module)
    val other = PlayerId(2)

    submit(
      simulation,
      place(sequence = 1L, entityType = module.Road, x = 3, y = 3),
      demolish(sequence = 2L, x = 3, y = 3, width = 1, height = 1)
    ) shouldBe List(Outcome.Accepted, Outcome.Accepted)
    submit(simulation, undo(3L, target = 1L)) shouldBe List(Outcome.Rejected(Rejection.Engine.UndoTargetChanged))
    submit(simulation, place(sequence = 4L, entityType = module.Road, x = 3, y = 3), undo(5L, target = 2L)) shouldBe
      List(Outcome.Accepted, Outcome.Rejected(Rejection.Engine.PlacementBlocked("free")))
    submit(
      simulation,
      undo(6L, target = 42L),
      undo(sequence = 7L, target = 4L, space = unmapped),
      undo(8L, target = 4L),
      undo(10L, target = 4L)
    ) shouldBe List(
      Outcome.Rejected(Rejection.Engine.NothingToUndo),
      Outcome.Rejected(Rejection.Engine.NothingToUndo),
      Outcome.Accepted,
      Outcome.Rejected(Rejection.Engine.NothingToUndo)
    )
    submit(
      simulation,
      place(sequence = 9L, entityType = module.Road, x = 10, y = 10).copy(player = other),
      undo(sequence = 10L, target = 9L, by = other),
      undo(sequence = 11L, target = 2L, by = other)
    ) shouldBe List(
      Outcome.Accepted,
      Outcome.Rejected(Refused("locked")),
      Outcome.Rejected(Rejection.Engine.NothingToUndo)
    )
    simulation.inspect(mapped)(_.count(module.Road)) shouldBe 1
  }

  it should "undo actions only within the undo window" in {
    val module = Hamlet()
    val simulation = create(module)
    submit(
      simulation,
      place(sequence = 1L, entityType = module.Road, x = 3, y = 3),
      place(sequence = 2L, entityType = module.Road, x = 5, y = 5)
    ): Unit
    (0 until 3).foreach(_ => simulation.step())

    submit(simulation, undo(sequence = 1L, target = 1L, tick = 3L)) shouldBe List(Outcome.Accepted)
    simulation.step()

    simulation.snapshot().spaces.map(_.undo) shouldBe Vector(Vector.empty, Vector.empty)
    submit(simulation, undo(sequence = 1L, target = 2L, tick = 4L)) shouldBe
      List(Outcome.Rejected(Rejection.Engine.NothingToUndo))
    simulation.inspect(mapped)(_.count(module.Road)) shouldBe 1
  }

  it should "keep a limited number of undo records per player" in {
    val module = Hamlet()
    val simulation = create(module)
    val other = PlayerId(0)
    submit(
      simulation,
      place(sequence = 1L, entityType = module.Road, x = 3, y = 3),
      place(sequence = 2L, entityType = module.Road, x = 5, y = 5),
      place(sequence = 1L, entityType = module.Road, x = 9, y = 9).copy(player = other),
      place(sequence = 3L, entityType = module.Road, x = 7, y = 7)
    ): Unit
    simulation.step()

    simulation.snapshot().spaces.head.undo.map(entry => (entry.player, entry.sequence, entry.tick)) shouldBe Vector(
      (other, 1L, Tick(0L)),
      (player, 2L, Tick(0L)),
      (player, 3L, Tick(0L))
    )
    submit(simulation, undo(sequence = 1L, target = 1L, tick = 1L)) shouldBe
      List(Outcome.Rejected(Rejection.Engine.NothingToUndo))

    val disabled = create(Hamlet(undo = UndoSettings(window = 3L, depth = 0)))
    submit(disabled, place(sequence = 1L, entityType = module.Road, x = 3, y = 3), undo(2L, target = 1L)) shouldBe
      List(Outcome.Accepted, Outcome.Rejected(Rejection.Engine.NothingToUndo))
  }

  it should "undo older actions of a player" in {
    val module = Hamlet()
    val simulation = create(module)
    submit(
      simulation,
      place(sequence = 1L, entityType = module.Road, x = 9, y = 9).copy(player = PlayerId(0)),
      place(sequence = 1L, entityType = module.Road, x = 3, y = 3),
      place(sequence = 2L, entityType = module.Road, x = 5, y = 5)
    ): Unit

    submit(simulation, undo(3L, target = 1L)) shouldBe List(Outcome.Accepted)

    simulation.inspect(mapped) { view =>
      Seq((3, 3), (5, 5), (9, 9)).map((x, y) => view.occupant(TileCoordinate(x = x, y = y)).isEmpty)
    } shouldBe Seq(true, false, false)
  }

  it should "undo the newest action with the given sequence" in {
    val module = Hamlet()
    val simulation = create(module)
    submit(simulation, place(sequence = 1L, entityType = module.Road, x = 3, y = 3)): Unit
    simulation.step()

    submit(
      simulation,
      place(sequence = 1L, entityType = module.Road, x = 5, y = 5, tick = 1L),
      undo(sequence = 2L, target = 1L, tick = 1L)
    ) shouldBe List(Outcome.Accepted, Outcome.Accepted)

    simulation.inspect(mapped)(view => (view.occupant(TileCoordinate(x = 3, y = 3)).isEmpty, view.count(module.Road))) shouldBe
      (false, 1)
  }

  it should "probe undos without changing the state" in {
    val module = Hamlet()
    val simulation = create(module)
    submit(simulation, place(sequence = 1L, entityType = module.Road, x = 3, y = 3)): Unit
    simulation.step()
    val road = simulation.inspect(mapped)(_.occupant(TileCoordinate(x = 3, y = 3)))
    val state = simulation.snapshot()

    probe(simulation, undo(sequence = 2L, target = 1L, tick = 1L)) shouldBe ProbeResult.Undoing(
      UndoPlan(
        player = player,
        sequence = 1L,
        tick = Tick(0L),
        price = 5L,
        removing = Vector(road),
        restoring = Vector.empty
      ),
      price = -5L
    )
    probe(simulation, undo(sequence = 3L, target = 7L, tick = 1L)) shouldBe
      ProbeResult.Rejected(Rejection.Engine.NothingToUndo)

    simulation.snapshot() shouldBe state
  }

  it should "restore undo records and reject invalid ones" in {
    val module = Hamlet()
    val simulation = create(module)
    submit(
      simulation,
      place(sequence = 1L, entityType = module.Road, x = 3, y = 3),
      place(sequence = 2L, entityType = module.House, x = 4, y = 3, orientation = Some(Orientation.Rotated0))
    ): Unit
    submit(simulation, demolish(sequence = 3L, x = 3, y = 3, width = 3, height = 1)): Unit
    simulation.step()
    val saved = simulation.snapshot()
    val settings = SimulationSettings(partitions = 1, wheelSize = 8, initialCapacity = 4)
    val loaded = Hamlet()
    val restored = Simulation.restore(module = loaded, state = saved, settings = settings)

    restored.snapshot() shouldBe saved
    restored.submit(Seq(undo(sequence = 1L, target = 3L, tick = 1L))).map(_.outcome) shouldBe List(Outcome.Accepted)
    restored.inspect(mapped)(view => (view.count(loaded.Road), view.count(loaded.House))) shouldBe (1, 1)

    def withRemoved(edit: EntityTypeState => EntityTypeState): SimulationState =
      saved.copy(spaces =
        saved.spaces.map(space => space.copy(undo = space.undo.map(entry => entry.copy(removed = entry.removed.map(edit)))))
      )
    def rejects(state: SimulationState)(using Position): Assertion =
      an[IllegalArgumentException] should be thrownBy Simulation.restore(module = Hamlet(), state = state, settings = settings)

    rejects(saved.copy(spaces = saved.spaces.map(_.copy(undo = saved.spaces.head.undo)).updated(0, saved.spaces.head)))
    rejects(withRemoved(_.copy(name = "hamlet.unknown")))
    rejects(withRemoved(_.copy(name = "hamlet.settler", columns = Vector.empty)))
    rejects(withRemoved(state => state.copy(columns = state.columns.drop(1))))
    saved.spaces.head.undo.flatMap(_.removed).map(_.name) shouldBe Vector("hamlet.road", "hamlet.house")
  }

  private val player = PlayerId(1)
  private val mapped = SpaceId(0)
  private val unmapped = SpaceId(1)

  private def create(
    module: Hamlet,
    partitions: Int = 1,
    structures: Vector[MapContent.Structure] = Vector.empty
  ): Simulation =
    Simulation.create(
      module = module,
      seed = 5L,
      spaces = Seq(mapped, unmapped),
      settings = SimulationSettings(partitions = partitions, wheelSize = 8, initialCapacity = 4),
      maps = SortedMap(mapped -> MapContent.flat(MapSize(width = 20, height = 20)).copy(structures = structures))
    )

  private def place(
    sequence: Long,
    entityType: EntityType,
    x: Int,
    y: Int,
    orientation: Option[Orientation] = None,
    space: SpaceId = mapped,
    tick: Long = 0L
  ): InputAction =
    InputAction(
      tick = Tick(tick),
      player = player,
      sequence = sequence,
      space = space,
      payload = Payload.Core(
        CoreAction.Place(entityType = entityType.name, origin = TileCoordinate(x = x, y = y), orientation = orientation)
      )
    )

  private def demolish(
    sequence: Long,
    x: Int,
    y: Int,
    width: Int,
    height: Int,
    space: SpaceId = mapped,
    tick: Long = 0L
  ): InputAction =
    InputAction(
      tick = Tick(tick),
      player = player,
      sequence = sequence,
      space = space,
      payload = Payload.Core(
        CoreAction.Demolish(TileRectangle(origin = TileCoordinate(x = x, y = y), width = width, height = height))
      )
    )

  private def line(
    sequence: Long,
    entityType: EntityType,
    from: (Int, Int),
    to: (Int, Int),
    routing: Routing = Routing.Straight,
    tick: Long = 0L
  ): InputAction =
    InputAction(
      tick = Tick(tick),
      player = player,
      sequence = sequence,
      space = mapped,
      payload = Payload.Core(
        CoreAction.PlaceLine(
          entityType = entityType.name,
          from = TileCoordinate(x = from._1, y = from._2),
          to = TileCoordinate(x = to._1, y = to._2),
          routing = routing
        )
      )
    )

  private def area(
    sequence: Long,
    entityType: EntityType,
    x: Int,
    y: Int,
    width: Int,
    height: Int,
    tick: Long = 0L
  ): InputAction =
    InputAction(
      tick = Tick(tick),
      player = player,
      sequence = sequence,
      space = mapped,
      payload = Payload.Core(
        CoreAction.PlaceArea(
          entityType = entityType.name,
          area = TileRectangle(origin = TileCoordinate(x = x, y = y), width = width, height = height)
        )
      )
    )

  private def undo(
    sequence: Long,
    target: Long,
    tick: Long = 0L,
    by: PlayerId = player,
    space: SpaceId = mapped
  ): InputAction =
    InputAction(
      tick = Tick(tick),
      player = by,
      sequence = sequence,
      space = space,
      payload = Payload.Core(CoreAction.Undo(target))
    )

  private def submit(simulation: Simulation, inputs: InputAction*): List[Outcome] =
    simulation.submit(inputs).map(_.outcome).toList

  private def probe(simulation: Simulation, input: InputAction): ProbeResult =
    input.payload match {
      case Payload.Core(action)    => simulation.probe(space = input.space, player = input.player, action = action)
      case Payload.Module(_, _, _) => fail("Expected a core action")
    }

  private def candidate(entityType: EntityType, x: Int, y: Int): Candidate =
    Candidate(
      entityType = entityType,
      origin = TileCoordinate(x = x, y = y),
      orientation = Orientation.Rotated0,
      variant = 0,
      faction = FactionId.Empty
    )

  private def scenario(partitions: Int, probing: Boolean = false): (List[Outcome], SimulationState, SimulationCaches) = {
    val module = Hamlet()
    val simulation = create(module, partitions)
    val outcomes = (0 until 40).flatMap { tick =>
      val inputs = Seq(
        place(sequence = 1L, entityType = module.Road, x = (tick * 7) % 20, y = (tick * 3) % 20, tick = tick.toLong),
        place(sequence = 2L, entityType = module.House, x = (tick * 7 + 1) % 20, y = (tick * 3) % 20, tick = tick.toLong)
      ) ++ Option.when(tick % 9 == 8)(
        demolish(sequence = 3L, x = tick % 15, y = tick % 13, width = 5, height = 5, tick = tick.toLong)
      ) ++
        Option.when(tick % 5 == 2) {
          val routing = Routing.values(tick % 3)
          line(
            sequence = 4L,
            entityType = module.Road,
            from = (tick * 3 % 20, tick % 20),
            to = (tick * 5 % 20, tick * 11 % 20),
            routing = routing,
            tick = tick.toLong
          )
        } ++ Option.when(tick % 7 == 3)(
          area(
            sequence = 5L,
            entityType = module.Plaza,
            x = tick % 16,
            y = tick * 3 % 16,
            width = 4,
            height = 4,
            tick = tick.toLong
          )
        ) ++
        Option.when(tick % 4 == 1)(undo(sequence = 6L, target = (tick % 3 + 1).toLong, tick = tick.toLong))
      val results =
        if (probing)
          inputs.toList.map { input =>
            val probed = probe(simulation, input).outcome
            submit(simulation, input): Unit
            probed
          }
        else submit(simulation, inputs*)
      simulation.step()
      results
    }.toList
    (outcomes, simulation.snapshot(), simulation.caches())
  }
}

object SimulationCoreActionsSpec {
  final case class Refused(reason: String) extends Rejection {
    override def text: TextRef = TextRef(key = "test.rejection.refused")
  }

  final class Hamlet(despawnFirst: Boolean = false, undo: UndoSettings = UndoSettings(window = 3L, depth = 2))
      extends GameModule {
    val trace: mutable.ListBuffer[String] = mutable.ListBuffer.empty

    object Road
        extends EntityType(
          name = "hamlet.road",
          phase = Phase.Terrain,
          placement = Some(Placement(Vector(Placement.Variant(Footprint.rectangle(width = 1, height = 1)))))
        ) {
      override def update(context: EntityContext.Update): WakeRequest = WakeRequest.Never
    }

    object House
        extends EntityType(
          name = "hamlet.house",
          phase = Phase.Buildings,
          placement = Some(
            Placement(
              variants = Vector(Placement.Variant(Footprint.rectangle(width = 2, height = 1))),
              orientations = Vector(Orientation.Rotated0, Orientation.Rotated90),
              conditions = Condition.Near(types = Vector("hamlet.road"), distance = 1, label = "road-access")
            )
          )
        ) {
      val residents: Column.OfInt = intColumn("residents")
      val roads: Column.OfInt = intColumn("roads")

      override def update(context: EntityContext.Update): WakeRequest = {
        val area = context.placementOf(context.self).area
        val x = Math.max(0, area.origin.x - 2)
        val y = Math.max(0, area.origin.y - 2)
        val around = TileRectangle(
          origin = TileCoordinate(x = x, y = y),
          width = area.origin.x + area.width + 2 - x,
          height = area.origin.y + area.height + 2 - y
        )
        var found = 0
        context.foreach(Road, around)(_ => found += 1)
        context.set(roads, found)
        trace += s"update ${context.tick.value} ${context.self.index} ${context.get(residents)} $found"
        WakeRequest.at(Tick(context.tick.value + 2L))
      }
    }

    object Settler extends EntityType(name = "hamlet.settler", phase = Phase.Walkers) {
      override def update(context: EntityContext.Update): WakeRequest = WakeRequest.Never
    }

    object Wall
        extends EntityType(
          name = "hamlet.wall",
          phase = Phase.Terrain,
          placement = Some(
            Placement(Vector(Placement.Variant(Footprint.rectangle(width = 1, height = 1))), partial = Placement.Partial.Reject)
          )
        ) {
      override def update(context: EntityContext.Update): WakeRequest = WakeRequest.Never
    }

    abstract class Lining(typeName: String, partial: Placement.Partial)
        extends EntityType(
          name = typeName,
          phase = Phase.Terrain,
          placement = Some(
            Placement(
              variants = Vector(Placement.Variant(Footprint.rectangle(width = 1, height = 1))),
              conditions = Condition.Near(types = Vector("hamlet.road"), distance = 1, label = "road-access"),
              partial = partial
            )
          )
        ) {
      override def update(context: EntityContext.Update): WakeRequest = WakeRequest.Never
    }

    object Hedge extends Lining(typeName = "hamlet.hedge", partial = Placement.Partial.Skip)

    object Fence extends Lining(typeName = "hamlet.fence", partial = Placement.Partial.Reject)

    object Plaza
        extends EntityType(
          name = "hamlet.plaza",
          phase = Phase.Terrain,
          placement = Some(
            Placement(
              Vector(Placement.Variant(Footprint.rectangle(width = 2, height = 2))),
              effects = Vector(AreaEffect.Contribution("hamlet.appeal", Vector(4, -1)))
            )
          )
        ) {
      override def update(context: EntityContext.Update): WakeRequest = WakeRequest.Never
    }

    object Handler extends PlacementHandler {
      override def validate(view: SystemView, plan: PlacementPlan): PlacementHandler.Verdict = {
        val placements = plan.placements.map(candidate => s"${candidate.origin} ${candidate.orientation}")
        trace += s"validate ${plan.entityType.name} ${placements.mkString(", ")} skipped [${plan.skipped.mkString(", ")}]"
        if (plan.placements.exists(_.origin.x == 13)) PlacementHandler.Verdict.Rejected(Refused("expensive"))
        else PlacementHandler.Verdict.Approved(price = 5L)
      }

      override def initialize(context: SpawnContext, candidate: Candidate): Unit =
        if (candidate.entityType eq House) context.set(House.residents, 3)

      override def apply(context: SystemView.Commit, plan: PlacementPlan, price: Long, placed: Vector[EntityId]): Unit =
        trace += s"placed ${plan.entityType.name} $price ${placed.map(_.index).mkString(", ")}"

      override def validate(view: SystemView, plan: DemolitionPlan): PlacementHandler.Verdict =
        if (plan.area.contains(TileCoordinate(x = 19, y = 19))) PlacementHandler.Verdict.Rejected(Refused("protected"))
        else PlacementHandler.Verdict.Approved(price = 2L)

      override def apply(context: SystemView.Commit, plan: DemolitionPlan, price: Long): Unit = {
        trace += s"demolished $price ${plan.entities.map(id => s"${id.index}:${context.isAlive(id)}")}"
        if (despawnFirst) plan.entities.headOption.foreach(context.despawn)
      }

      override def validate(view: SystemView, plan: UndoPlan): PlacementHandler.Verdict = {
        trace += s"check undo ${plan.sequence} ${plan.tick.value} ${plan.price} ${plan.removing.map(_.index)} " +
          plan.restoring
            .map(candidate => s"${candidate.entityType.name} ${candidate.origin} ${candidate.orientation}")
            .mkString(", ")
        if (plan.sequence == 9L) PlacementHandler.Verdict.Rejected(Refused("locked"))
        else PlacementHandler.Verdict.Approved(price = -plan.price)
      }

      override def apply(context: SystemView.Commit, plan: UndoPlan, price: Long, restored: Vector[EntityId]): Unit =
        trace += s"undone ${plan.sequence} $price ${plan.removing.map(id => s"${id.index}:${context.isAlive(id)}")} " +
          restored.map(id => s"${id.index}:${context.isAlive(id)}")
    }

    override val id: ModuleId = ModuleId("hamlet")
    override val apiVersion: Int = EngineApi.Version
    override val schemaVersion: Int = 1
    override val behaviorVersion: Int = 1
    override val entityTypes: Seq[EntityType] = Seq(Road, House, Settler, Wall, Plaza, Hedge, Fence)
    override val tileLayers: Seq[TileLayer] = Seq.empty
    override val areaEffects: Seq[AreaEffect] = Seq(
      AreaEffect(
        name = "hamlet.appeal",
        range = 3,
        distance = Distance.Chebyshev,
        falloff = (parameters, distance) => parameters(0) + parameters(1) * distance
      )
    )
    override val movementLayers: Seq[MovementLayer] = Seq.empty
    override val costProfiles: Seq[CostProfile] = Seq.empty
    override val transitions: Seq[Transition] = Seq.empty
    override val pathingSettings: PathingSettings = PathingSettings.Disabled
    override val placementConditions: Seq[PlacementCondition] = Seq.empty
    override val placementHandler: PlacementHandler = Handler
    override val undoSettings: UndoSettings = undo
    override val systems: Seq[SimulationSystem[?]] = Seq.empty
    override val eventHandlers: Seq[EventHandler] = Seq.empty
    override val actionHandlers: Seq[ActionHandler] = Seq.empty
    override val randomPurposes: Seq[RandomPurpose] = Seq.empty
    override val migrations: Seq[ModuleMigration] = Seq.empty

    override def initialize(context: SystemView.Setup): Unit =
      trace += s"setup ${context.space.value} ${context.count(Road)} ${context.count(House)}"
  }
}
