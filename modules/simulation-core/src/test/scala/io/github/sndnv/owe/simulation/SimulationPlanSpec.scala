package io.github.sndnv.owe.simulation

import io.github.sndnv.owe.api.core.SpaceId
import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.effect.AreaEffect
import io.github.sndnv.owe.api.entity.EntityContext
import io.github.sndnv.owe.api.entity.EntityType
import io.github.sndnv.owe.api.entity.Phase
import io.github.sndnv.owe.api.entity.WakeRequest
import io.github.sndnv.owe.api.event.EventHandler
import io.github.sndnv.owe.api.input.ActionHandler
import io.github.sndnv.owe.api.input.CoreAction
import io.github.sndnv.owe.api.input.InputAction
import io.github.sndnv.owe.api.input.Outcome
import io.github.sndnv.owe.api.input.Payload
import io.github.sndnv.owe.api.input.PlayerId
import io.github.sndnv.owe.api.input.Rejection
import io.github.sndnv.owe.api.input.Routing
import io.github.sndnv.owe.api.map.Footprint
import io.github.sndnv.owe.api.map.MapSize
import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.api.map.TileLayer
import io.github.sndnv.owe.api.map.TileOffset
import io.github.sndnv.owe.api.map.TileRectangle
import io.github.sndnv.owe.api.module.EngineApi
import io.github.sndnv.owe.api.module.GameModule
import io.github.sndnv.owe.api.module.ModuleId
import io.github.sndnv.owe.api.module.migration.ModuleMigration
import io.github.sndnv.owe.api.movement.CostProfile
import io.github.sndnv.owe.api.movement.MovementLayer
import io.github.sndnv.owe.api.movement.PathingSettings
import io.github.sndnv.owe.api.movement.Transition
import io.github.sndnv.owe.api.placement.Candidate
import io.github.sndnv.owe.api.placement.Condition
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

import scala.collection.immutable.SortedMap
import scala.collection.mutable

class SimulationPlanSpec extends AnyFlatSpec with Matchers {
  import SimulationPlanSpec.Fairground

  "A Simulation" should "check each candidate of an area against the candidates accepted before it" in {
    val module = Fairground()
    val simulation = create(module)

    submit(
      simulation,
      core(
        1L,
        CoreAction.PlaceArea(
          entityType = module.Stall.name,
          area = TileRectangle(origin = TileCoordinate(x = 3, y = 3), width = 1, height = 4)
        )
      )
    ) shouldBe
      List(Outcome.Partial(Vector(TileCoordinate(x = 3, y = 4), TileCoordinate(x = 3, y = 6))))
    occupied(simulation, (3 to 6).map(y => TileCoordinate(x = 3, y = y))) shouldBe Seq(true, false, true, false)
  }

  it should "keep the spacing that conditions require between the candidates of an area" in {
    val module = Fairground()
    val simulation = create(module)

    submit(
      simulation,
      core(
        1L,
        CoreAction.PlaceArea(
          entityType = module.Well.name,
          area = TileRectangle(origin = TileCoordinate(x = 2, y = 10), width = 7, height = 1)
        )
      )
    ) shouldBe
      List(Outcome.Partial(Vector(3, 4, 6, 7).map(x => TileCoordinate(x = x, y = 10))))
    occupied(simulation, (2 to 8).map(x => TileCoordinate(x = x, y = 10))) shouldBe
      Seq(true, false, false, true, false, false, true)
  }

  it should "measure the distance to earlier candidates from any tile of a wider candidate" in {
    val module = Fairground()
    val simulation = create(module)

    submit(
      simulation,
      core(
        1L,
        CoreAction.PlaceArea(
          entityType = module.Wing.name,
          area = TileRectangle(origin = TileCoordinate(x = 2, y = 18), width = 9, height = 1)
        )
      )
    ) shouldBe
      List(Outcome.Partial(Vector(TileCoordinate(x = 5, y = 18))))
    occupied(simulation, (2 to 10).map(x => TileCoordinate(x = x, y = 18))) shouldBe
      Seq(true, true, true, false, true, true, true, false, false)
  }

  it should "connect the segments of a line to the segments placed before them" in {
    val module = Fairground()
    val simulation = create(module)
    val path =
      CoreAction.PlaceLine(
        entityType = module.Path.name,
        from = TileCoordinate(x = 3, y = 15),
        to = TileCoordinate(x = 9, y = 15),
        routing = Routing.Straight
      )

    submit(simulation, core(1L, path)) shouldBe List(Outcome.Rejected(Rejection.Engine.PlacementBlocked("connected")))
    submit(
      simulation,
      core(2L, CoreAction.Place(entityType = module.Road.name, origin = TileCoordinate(x = 2, y = 15), orientation = None)),
      core(3L, path)
    ) shouldBe
      List(Outcome.Accepted, Outcome.Accepted)
    occupied(simulation, (3 to 9).map(x => TileCoordinate(x = x, y = 15))) shouldBe Seq.fill(7)(true)
  }

  it should "let the children of atomic structures see their parent and earlier siblings" in {
    val module = Fairground()
    val simulation = create(module)

    submit(
      simulation,
      core(1L, CoreAction.Place(entityType = module.Pavilion.name, origin = TileCoordinate(x = 12, y = 2), orientation = None))
    ) shouldBe
      List(Outcome.Accepted)
    val counts = simulation.inspect(space)(view => Seq(module.Pavilion, module.Lantern, module.Banner).map(view.count))
    counts shouldBe Seq(1, 1, 1)
  }

  it should "give custom conditions the candidates accepted before the one they check" in {
    val module = Fairground()
    val simulation = create(module)

    submit(
      simulation,
      core(
        1L,
        CoreAction.PlaceArea(
          entityType = module.Booth.name,
          area = TileRectangle(origin = TileCoordinate(x = 12, y = 10), width = 3, height = 1)
        )
      )
    ) shouldBe
      List(Outcome.Partial(Vector(TileCoordinate(x = 13, y = 10), TileCoordinate(x = 14, y = 10))))
    module.trace.toList shouldBe List(
      s"${TileCoordinate(x = 12, y = 10)} after []",
      s"${TileCoordinate(x = 13, y = 10)} after [${TileCoordinate(x = 12, y = 10)}]",
      s"${TileCoordinate(x = 14, y = 10)} after [${TileCoordinate(x = 12, y = 10)}]"
    )
  }

  it should "probe plans without changing state and predict what applying them does" in {
    def scenario(probing: Boolean): (SimulationState, SimulationCaches, List[(Outcome, Option[Outcome])]) = {
      val module = Fairground()
      val simulation = create(module)
      val actions = List(
        CoreAction.PlaceArea(
          entityType = module.Stall.name,
          area = TileRectangle(origin = TileCoordinate(x = 3, y = 3), width = 1, height = 4)
        ),
        CoreAction.PlaceArea(
          entityType = module.Well.name,
          area = TileRectangle(origin = TileCoordinate(x = 2, y = 10), width = 7, height = 1)
        ),
        CoreAction.Place(entityType = module.Road.name, origin = TileCoordinate(x = 2, y = 15), orientation = None),
        CoreAction.PlaceLine(
          entityType = module.Path.name,
          from = TileCoordinate(x = 3, y = 15),
          to = TileCoordinate(x = 9, y = 15),
          routing = Routing.Straight
        ),
        CoreAction.Place(entityType = module.Pavilion.name, origin = TileCoordinate(x = 12, y = 2), orientation = None),
        CoreAction.PlaceArea(
          entityType = module.Booth.name,
          area = TileRectangle(origin = TileCoordinate(x = 12, y = 10), width = 3, height = 1)
        )
      )
      val outcomes = actions.zipWithIndex.map { (action, position) =>
        val predicted = Option.when(probing) {
          val before = (simulation.snapshot(), simulation.caches())
          val result = simulation.probe(space = space, player = player, action = action)
          (simulation.snapshot(), simulation.caches()) shouldBe before
          result.outcome
        }
        val applied = simulation.submit(
          Seq(
            InputAction(
              tick = simulation.tick,
              player = player,
              sequence = position.toLong,
              space = space,
              payload = Payload.Core(action)
            )
          )
        )
        simulation.step()
        (applied.head.outcome, predicted)
      }
      (simulation.snapshot(), simulation.caches(), outcomes)
    }

    val (state, caches, outcomes) = scenario(probing = true)
    val (plainState, plainCaches, plainOutcomes) = scenario(probing = false)

    outcomes.foreach((applied, predicted) => predicted shouldBe Some(applied))
    (state, caches, outcomes.map(_._1)) shouldBe (plainState, plainCaches, plainOutcomes.map(_._1))
  }

  private val player = PlayerId(1)
  private val space = SpaceId(0)

  private def create(module: Fairground): Simulation =
    Simulation.create(
      module = module,
      seed = 3L,
      spaces = Seq(space),
      settings = SimulationSettings(partitions = 1, wheelSize = 8, initialCapacity = 4),
      maps = SortedMap(space -> MapContent.flat(MapSize(width = 20, height = 20)))
    )

  private def core(sequence: Long, action: CoreAction): InputAction =
    InputAction(tick = Tick(0L), player = player, sequence = sequence, space = space, payload = Payload.Core(action))

  private def submit(simulation: Simulation, inputs: InputAction*): List[Outcome] =
    simulation.submit(inputs).map(_.outcome).toList

  private def occupied(simulation: Simulation, tiles: Seq[TileCoordinate]): Seq[Boolean] =
    simulation.inspect(space)(view => tiles.map(tile => !view.occupant(tile).isEmpty))
}

object SimulationPlanSpec {
  final class Fairground extends GameModule {
    val trace: mutable.ListBuffer[String] = mutable.ListBuffer.empty

    abstract class Piece(typeName: String, typePlacement: Placement)
        extends EntityType(name = typeName, phase = Phase.Buildings, placement = Some(typePlacement)) {
      override def update(context: EntityContext.Update): WakeRequest = WakeRequest.Never
    }

    private val tile = Placement.Variant(Footprint.rectangle(width = 1, height = 1))

    object Road extends Piece("fairground.road", Placement(Vector(tile)))

    object Stall
        extends Piece(
          "fairground.stall",
          Placement(
            variants = Vector(tile.copy(access = Vector(TileOffset(0, -1), TileOffset(-1, -1)))),
            conditions = Condition.Free(tiles = Condition.Tiles.Access, label = "access")
          )
        )

    object Well
        extends Piece(
          "fairground.well",
          Placement(
            variants = Vector(tile),
            conditions = Condition.Not(Condition.Near(types = Vector("fairground.well"), distance = 2), label = "spacing")
          )
        )

    object Path
        extends Piece(
          "fairground.path",
          Placement(
            variants = Vector(tile),
            conditions = Condition.Near(types = Vector("fairground.road", "fairground.path"), distance = 1, label = "connected")
          )
        )

    object Pavilion
        extends Piece(
          "fairground.pavilion",
          Placement(
            variants = Vector(
              Placement.Variant(
                Footprint.rectangle(width = 2, height = 2),
                slots = Vector(
                  Placement.Slot(TileOffset(2, 0), Vector("fairground.lantern")),
                  Placement.Slot(TileOffset(3, 0), Vector("fairground.banner"))
                )
              )
            ),
            assembly = Placement.Assembly.Atomic
          )
        )

    object Lantern
        extends Piece(
          "fairground.lantern",
          Placement(
            variants = Vector(tile),
            conditions = Condition.Near(types = Vector("fairground.pavilion"), distance = 1, label = "lit")
          )
        )

    object Banner
        extends Piece(
          "fairground.banner",
          Placement(
            variants = Vector(tile),
            conditions = Condition.Near(types = Vector("fairground.lantern"), distance = 1, label = "hung")
          )
        )

    object Wing
        extends Piece(
          "fairground.wing",
          Placement(
            variants = Vector(Placement.Variant(Footprint.rectangle(width = 3, height = 1))),
            conditions = Condition.Not(Condition.Near(types = Vector("fairground.wing"), distance = 1), label = "spacing")
          )
        )

    object Booth
        extends Piece(
          "fairground.booth",
          Placement(variants = Vector(tile), conditions = Condition.Custom(name = "fairground.alone", label = "alone"))
        )

    object Alone extends PlacementCondition {
      override val name: String = "fairground.alone"
      override val cost: Condition.Cost = Condition.Cost.Custom

      override def check(view: SystemView, candidate: Candidate, planned: Vector[Candidate]): Boolean = {
        trace += s"${candidate.origin} after [${planned.map(_.origin).mkString(", ")}]"
        planned.isEmpty
      }
    }

    override val id: ModuleId = ModuleId("fairground")
    override val apiVersion: Int = EngineApi.Version
    override val schemaVersion: Int = 1
    override val behaviorVersion: Int = 1
    override val entityTypes: Seq[EntityType] = Seq(Road, Stall, Well, Path, Pavilion, Lantern, Banner, Wing, Booth)
    override val tileLayers: Seq[TileLayer] = Seq.empty
    override val areaEffects: Seq[AreaEffect] = Seq.empty
    override val movementLayers: Seq[MovementLayer] = Seq.empty
    override val costProfiles: Seq[CostProfile] = Seq.empty
    override val transitions: Seq[Transition] = Seq.empty
    override val pathingSettings: PathingSettings = PathingSettings.Disabled
    override val placementConditions: Seq[PlacementCondition] = Seq(Alone)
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
