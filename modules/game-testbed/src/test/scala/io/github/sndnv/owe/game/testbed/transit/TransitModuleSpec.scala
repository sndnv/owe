package io.github.sndnv.owe.game.testbed.transit

import io.github.sndnv.owe.api.core.FactionId
import io.github.sndnv.owe.api.core.SpaceId
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.entity.EntityType
import io.github.sndnv.owe.api.input.CoreAction
import io.github.sndnv.owe.api.input.InputAction
import io.github.sndnv.owe.api.input.Outcome
import io.github.sndnv.owe.api.input.Payload
import io.github.sndnv.owe.api.input.PlayerId
import io.github.sndnv.owe.api.input.Routing
import io.github.sndnv.owe.api.map.Distance
import io.github.sndnv.owe.api.map.Orientation
import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.api.map.TileRectangle
import io.github.sndnv.owe.api.module.migration.ColumnState
import io.github.sndnv.owe.api.movement.MovementStatus
import io.github.sndnv.owe.simulation.Simulation
import io.github.sndnv.owe.simulation.SimulationSettings
import io.github.sndnv.owe.simulation.map.MapContent
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.immutable.SortedMap
import scala.collection.mutable

class TransitModuleSpec extends AnyFlatSpec with Matchers {
  import TransitModuleSpec.at
  import TransitModuleSpec.create
  import TransitModuleSpec.entitiesOf
  import TransitModuleSpec.ledgerOf
  import TransitModuleSpec.script
  import TransitModuleSpec.space
  import TransitModuleSpec.submit

  "A transit" should "carry its walkers along streets, ramps, docks, walls and meadows" in {
    val module = TransitModule(TransitFactorySpec.defaults)
    val types = module.types
    val simulation = create(module = module, layout = TransitLayout.SingleDistrict, structures = TransitLayout.District)
    val gatehouses = Set(at(20, 8), at(30, 8))
    val gardens = (12 to 16).map(x => at(x, 6)).toSet
    val seen = mutable.TreeSet.empty[String]

    val outcomes = (0 until 360).flatMap { tick =>
      val results = submit(simulation, script(tick)*).map(outcome => (tick, outcome.toString))
      simulation.step()
      simulation.inspect(space) { view =>
        view.foreach(types.Cart) { cart =>
          val location = view.locationOf(cart)
          if (location.layer == TransitLayers.Lake.name) seen += "cart on the lake"
          if (location.tile == at(34, 6)) seen += "cart on the ramp"
          if (location.tile.x == 42 && location.tile.y < 8) seen += "cart on the steps"
        }
        view.foreach(types.Priest) { priest =>
          val tile = view.locationOf(priest).tile
          if (gardens.contains(tile)) seen += "priest in a garden"
          if (gatehouses.contains(tile) && view.statusOf(priest) == MovementStatus.Roaming)
            seen += "roaming priest at a gatehouse"
        }
        view.foreach(types.Buyer) { buyer =>
          val tile = view.locationOf(buyer).tile
          if (gatehouses.contains(tile)) seen += "buyer at a gatehouse"
          if (gardens.contains(tile)) seen += "buyer in a garden"
          if (tile == at(34, 6)) seen += "buyer on the ramp"
        }
        view.foreach(types.Guard) { guard =>
          if (view.locationOf(guard).layer == TransitLayers.Wall.name) seen += "guard on the wall"
          if (view.statusOf(guard) == MovementStatus.Blocked) seen += "guard blocked"
        }
        view.foreach(types.Reveler) { reveler =>
          val tile = view.locationOf(reveler).tile
          if (tick >= 95 && tile.x == 41 && tile.y < 12) seen += "reveler around the wall"
        }
        Seq(types.Priest, types.Buyer, types.Cart, types.Guard, types.Reveler).foreach { walker =>
          view.foreach(walker)(entity => if (view.statusOf(entity) == MovementStatus.Waiting) seen += "walker waiting")
        }
        view.foreach(types.Storage) { storage =>
          if (view.get(types.Storage.visits, storage) > 0) seen += s"storage at ${view.placementOf(storage).origin.x} visited"
        }
      }
      results
    }

    outcomes shouldBe Vector(
      (0, "Accepted"),
      (1, "Accepted"),
      (2, "Accepted"),
      (3, "Rejected(PlacementBlocked(free))"),
      (40, "Accepted"),
      (70, "Accepted"),
      (95, "Accepted"),
      (150, "Accepted"),
      (180, "Accepted"),
      (220, "Accepted"),
      (260, "Accepted"),
      (300, "Accepted")
    )
    seen.toVector shouldBe Vector(
      "buyer at a gatehouse",
      "buyer on the ramp",
      "cart on the lake",
      "cart on the ramp",
      "guard blocked",
      "guard on the wall",
      "priest in a garden",
      "reveler around the wall",
      "storage at 36 visited",
      "storage at 4 visited",
      "walker waiting"
    )
    ledgerOf(simulation, module) shouldBe Vector(132, 127, 11, 21, 23, 6, 29, 22, 8)
    val storages = entitiesOf(simulation, types.Storage)
    simulation.inspect(space) { view =>
      storages.map { storage =>
        (view.placementOf(storage).origin, view.get(types.Storage.visits, storage), view.get(types.Storage.deliveries, storage))
      }
    } shouldBe Vector((at(4, 9), 86, 5), (at(18, 27), 0, 3))
  }

  it should "strand walkers without storages, temples or stairs" in {
    val module = TransitModule(TransitFactorySpec.defaults)
    val types = module.types
    val simulation = create(
      module = module,
      layout = TransitLayout.SingleDistrict,
      structures =
        TransitLayout.District.filterNot(structure => structure.entityType == types.Storage.name || structure.origin == at(2, 18))
    )

    simulation.step()
    submit(simulation, CoreAction.Demolish(TileRectangle(origin = at(9, 10), width = 2, height = 2))) shouldBe Seq(
      Outcome.Accepted
    )
    simulation.step()

    entitiesOf(simulation, types.Guard) shouldBe empty
    entitiesOf(simulation, types.Priest).size shouldBe 1
    ledgerOf(simulation, module) shouldBe Vector(0, 0, 0, 0, 0, 0, 0, 16, 0)
  }

  it should "keep the choices of its walkers within their reaches on tiled districts" in {
    val parameters = TransitFactorySpec.defaults.copy(storageReach = 20, festivalRange = 10)
    val module = TransitModule(parameters)
    val types = module.types
    val layout = TransitLayout(columns = 2, rows = 1)
    val simulation = create(module = module, layout = layout, structures = layout.structures)
    val choices = mutable.TreeSet.empty[String]

    (0 until 100).foreach { _ =>
      simulation.step()
      simulation.inspect(space) { view =>
        view.foreach(types.Guard) { guard =>
          val home = TileCoordinate.fromValue(view.get(types.Guard.home, guard))
          val post = TileCoordinate.fromValue(view.get(types.Guard.post, guard))
          choices += s"guard from ${home.x},${home.y} to ${post.x},${post.y}"
        }
        view.foreach(types.Cart) { cart =>
          val target = view.targetOf(cart)
          if (!target.isEmpty) choices += s"cart to ${view.placementOf(target).origin.x},${view.placementOf(target).origin.y}"
        }
        view.foreach(types.Buyer) { buyer =>
          val target = view.targetOf(buyer)
          val start = TileCoordinate.fromValue(view.get(types.Buyer.origin, buyer))
          if (!target.isEmpty && Distance.Chebyshev.between(start, view.placementOf(target).origin) > parameters.storageReach + 1)
            choices += "buyer beyond its reach"
          if (!target.isEmpty && start.x >= TransitLayout.Width) choices += "buyer in the second district"
        }
        view.foreach(types.Reveler) { reveler =>
          val target = TileCoordinate.fromValue(view.get(types.Reveler.target, reveler))
          if (view.statusOf(reveler) == MovementStatus.Idle) {
            if (Distance.Chebyshev.between(view.locationOf(reveler).tile, target) > parameters.festivalRange)
              choices += "reveler beyond its range"
            choices += s"reveler around ${target.x},${target.y}"
          }
        }
      }
    }

    choices.toVector shouldBe Vector(
      "buyer in the second district",
      "cart to 36,1",
      "cart to 4,9",
      "cart to 52,9",
      "cart to 84,1",
      "guard from 2,18 to 2,9",
      "guard from 2,9 to 2,18",
      "guard from 50,18 to 50,9",
      "guard from 50,9 to 50,18",
      "reveler around 42,22",
      "reveler around 90,22"
    )
  }
}

object TransitModuleSpec {
  val space: SpaceId = SpaceId(0)
  val player: PlayerId = PlayerId(0)

  def at(x: Int, y: Int): TileCoordinate = TileCoordinate(x = x, y = y)

  def script(tick: Int): Seq[CoreAction] = {
    def tile(x: Int, y: Int): TileRectangle = TileRectangle(origin = at(x, y), width = 1, height = 1)
    tick match {
      case 0 =>
        Seq(
          CoreAction.PlaceLine(
            entityType = "testbed-transit.road",
            from = at(27, 11),
            to = at(22, 11),
            routing = Routing.Pathfind
          )
        )
      case 1  => Seq(CoreAction.Demolish(tile(30, 8)))
      case 2  => Seq(CoreAction.Place(entityType = "testbed-transit.gatehouse", origin = at(30, 8), orientation = None))
      case 3  => Seq(CoreAction.Place(entityType = "testbed-transit.storage", origin = at(4, 9), orientation = None))
      case 40 => Seq(CoreAction.Demolish(tile(14, 8)))
      case 70 =>
        Seq(
          CoreAction.PlaceLine(entityType = "testbed-transit.road", from = at(13, 8), to = at(15, 8), routing = Routing.Pathfind)
        )
      case 95 =>
        Seq(
          CoreAction.PlaceLine(
            entityType = "testbed-transit.wall",
            from = at(41, 12),
            to = at(41, 31),
            routing = Routing.Straight
          )
        )
      case 150 => Seq(CoreAction.Demolish(tile(17, 26)))
      case 180 => Seq(CoreAction.Place(entityType = "testbed-transit.dock", origin = at(17, 26), orientation = None))
      case 220 => Seq(CoreAction.Demolish(TileRectangle(origin = at(36, 1), width = 2, height = 2)))
      case 260 => Seq(CoreAction.Demolish(tile(2, 9)))
      case 300 => Seq(CoreAction.Place(entityType = "testbed-transit.stairs", origin = at(2, 9), orientation = None))
      case _   => Seq.empty
    }
  }

  def create(module: TransitModule, layout: TransitLayout, structures: Vector[TransitLayout.Structure]): Simulation = {
    val tiles = MapContent.rowMajor(layout.size)
    val content = MapContent
      .generate(layout.size)(layout.height)
      .copy(
        layers = Vector(
          ColumnState.IntValues(TransitLayers.ground.name, tiles.map(layout.ground)),
          ColumnState.IntValues(TransitLayers.depth.name, tiles.map(layout.depth))
        ),
        structures = structures.map { structure =>
          MapContent.Structure(
            entityType = structure.entityType,
            origin = structure.origin,
            orientation = Orientation.Rotated0,
            variant = 0,
            faction = FactionId.Empty
          )
        }
      )
    Simulation.create(
      module = module,
      seed = 41L,
      spaces = Seq(space),
      settings = SimulationSettings(partitions = 1, wheelSize = 64, initialCapacity = 64),
      maps = SortedMap(space -> content)
    )
  }

  def submit(simulation: Simulation, actions: CoreAction*): Seq[Outcome] =
    simulation
      .submit(
        actions.zipWithIndex.map { (action, sequence) =>
          InputAction(
            tick = simulation.tick,
            player = player,
            sequence = sequence.toLong,
            space = space,
            payload = Payload.Core(action)
          )
        }
      )
      .map(_.outcome)

  def entitiesOf(simulation: Simulation, entityType: EntityType): Vector[EntityId] =
    simulation.inspect(space) { view =>
      val found = Vector.newBuilder[EntityId]
      view.foreach(entityType)(found += _)
      found.result()
    }

  def ledgerOf(simulation: Simulation, module: TransitModule): Vector[Int] = {
    val ledger = module.types.Ledger
    val entity = entitiesOf(simulation, ledger).head
    simulation.inspect(space)(view => (ledger.counts :+ ledger.covered).map(view.get(_, entity)))
  }
}
