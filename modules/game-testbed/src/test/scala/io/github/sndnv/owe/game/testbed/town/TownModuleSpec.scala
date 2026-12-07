package io.github.sndnv.owe.game.testbed.town

import io.github.sndnv.owe.api.core.FactionId
import io.github.sndnv.owe.api.core.SpaceId
import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.input.CoreAction
import io.github.sndnv.owe.api.input.InputAction
import io.github.sndnv.owe.api.input.Outcome
import io.github.sndnv.owe.api.input.Payload
import io.github.sndnv.owe.api.input.PlayerId
import io.github.sndnv.owe.api.map.MapSize
import io.github.sndnv.owe.api.map.Orientation
import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.api.map.TileRectangle
import io.github.sndnv.owe.simulation.Simulation
import io.github.sndnv.owe.simulation.SimulationSettings
import io.github.sndnv.owe.simulation.map.MapContent
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.immutable.SortedMap

class TownModuleSpec extends AnyFlatSpec with Matchers {
  "A town" should "grow, merge, visit and celebrate its homes" in {
    val module = TownModule(TownFactorySpec.defaults)
    val types = module.types
    val simulation = create(module)
    val homes = Seq((2, 7), (3, 7), (8, 7), (23, 7), (14, 7))

    submit(
      simulation,
      Seq(
        homes.map((x, y) =>
          CoreAction.Place(entityType = types.Home.name, origin = TileCoordinate(x = x, y = y), orientation = None)
        ),
        Seq((2, 10), (8, 10), (22, 10)).map((x, y) =>
          CoreAction.Place(entityType = types.Market.name, origin = TileCoordinate(x = x, y = y), orientation = None)
        ),
        Seq(
          CoreAction.Place(entityType = types.Farm.name, origin = TileCoordinate(x = 16, y = 6), orientation = None),
          CoreAction.Place(entityType = types.Shrine.name, origin = TileCoordinate(x = 17, y = 9), orientation = None)
        )
      ).flatten*
    ).forall(_ == Outcome.Accepted) shouldBe true
    val placed = homes.map((x, y) => simulation.inspect(space)(_.occupant(TileCoordinate(x = x, y = y))))
    val market = simulation.inspect(space)(_.occupant(TileCoordinate(x = 2, y = 10)))

    (0 until 30).foreach(_ => simulation.step())
    val celebrations = Seq(
      TownActions.celebrate(tick = Tick(30L), player = player, sequence = 1L, space = space, home = placed(2)),
      TownActions.celebrate(tick = Tick(30L), player = player, sequence = 2L, space = space, home = market)
    )
    simulation.submit(celebrations).map(_.outcome) shouldBe Seq(Outcome.Accepted, Outcome.Rejected(TownRejection.NotAHome))
    (30 until 100).foreach(_ => simulation.step())

    simulation.inspect(space) { view =>
      val ledger = Vector.newBuilder[EntityId]
      view.foreach(types.Ledger)(ledger += _)
      val residents = Vector.newBuilder[Int]
      view.foreach(types.Home)(home => residents += view.get(types.Home.residents, home))
      val farm = view.occupant(TileCoordinate(x = 16, y = 6))
      (
        placed.map(home => Option.when(view.isAlive(home))(view.placementOf(home).variant)),
        view.get(types.Farm.harvests, farm),
        view.get(types.Ledger.celebrations, ledger.result().head),
        view.get(types.Ledger.returned, ledger.result().head) > 0,
        residents.result().sum > 0,
        view.childrenOf(view.occupant(TileCoordinate(x = 17, y = 9))).size
      )
    } shouldBe (Seq(Some(2), None, Some(2), Some(0), Some(0)), 2, 1, true, true, 2)

    val visited = residentsOf(simulation, module)
    submit(
      simulation,
      Seq((2, 10), (8, 10), (22, 10)).map((x, y) =>
        CoreAction.Demolish(TileRectangle(origin = TileCoordinate(x = x, y = y), width = 2, height = 2))
      )*
    ) shouldBe Seq.fill(3)(Outcome.Accepted)
    (0 until 250).foreach(_ => simulation.step())

    residentsOf(simulation, module) should be < visited
  }

  it should "reject celebrations that are not module actions" in {
    val module = TownModule(TownFactorySpec.defaults)
    val simulation = create(module)
    val action =
      InputAction(tick = Tick(0L), player = player, sequence = 1L, space = space, payload = Payload.Core(CoreAction.Undo(1L)))

    simulation.inspect(space)(module.actions.Celebrate.validate(_, action)) shouldBe Some(TownRejection.Malformed)
  }

  private val space = SpaceId(0)
  private val player = PlayerId(0)
  private val mapSize = MapSize(width = 24, height = 12)

  private def create(module: TownModule): Simulation = {
    val roads = (0 until mapSize.width).toVector.map { x =>
      MapContent.Structure(
        entityType = "testbed-town.road",
        origin = TileCoordinate(x = x, y = 5),
        orientation = Orientation.Rotated0,
        variant = 0,
        faction = FactionId.Empty
      )
    }
    Simulation.create(
      module = module,
      seed = 5L,
      spaces = Seq(space),
      settings = SimulationSettings(partitions = 1, wheelSize = 64, initialCapacity = 16),
      maps = SortedMap(space -> MapContent.flat(mapSize).copy(structures = roads))
    )
  }

  private def residentsOf(simulation: Simulation, module: TownModule): Int =
    simulation.inspect(space) { view =>
      var total = 0
      view.foreach(module.types.Home)(home => total += view.get(module.types.Home.residents, home))
      total
    }

  private def submit(simulation: Simulation, actions: CoreAction*): Seq[Outcome] =
    simulation
      .submit(
        actions.zipWithIndex
          .map((action, sequence) =>
            InputAction(
              tick = simulation.tick,
              player = player,
              sequence = sequence.toLong,
              space = space,
              payload = Payload.Core(action)
            )
          )
      )
      .map(_.outcome)
}
