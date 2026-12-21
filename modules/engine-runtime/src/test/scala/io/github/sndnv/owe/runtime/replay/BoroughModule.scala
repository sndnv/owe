package io.github.sndnv.owe.runtime.replay

import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.effect.AreaEffect
import io.github.sndnv.owe.api.entity.EntityContext
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.entity.EntityType
import io.github.sndnv.owe.api.entity.Phase
import io.github.sndnv.owe.api.entity.SpawnContext
import io.github.sndnv.owe.api.entity.WakeRequest
import io.github.sndnv.owe.api.entity.column.Column
import io.github.sndnv.owe.api.entity.column.ColumnWriter
import io.github.sndnv.owe.api.event.EventHandler
import io.github.sndnv.owe.api.input.ActionHandler
import io.github.sndnv.owe.api.input.Rejection
import io.github.sndnv.owe.api.map.Footprint
import io.github.sndnv.owe.api.map.Orientation
import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.api.map.TileLayer
import io.github.sndnv.owe.api.map.TileLayers
import io.github.sndnv.owe.api.map.TileOffset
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
import io.github.sndnv.owe.api.placement.DemolitionPlan
import io.github.sndnv.owe.api.placement.Placement
import io.github.sndnv.owe.api.placement.PlacementCondition
import io.github.sndnv.owe.api.placement.PlacementHandler
import io.github.sndnv.owe.api.placement.PlacementPlan
import io.github.sndnv.owe.api.placement.SplitPart
import io.github.sndnv.owe.api.placement.UndoPlan
import io.github.sndnv.owe.api.placement.UndoSettings
import io.github.sndnv.owe.api.random.RandomPurpose
import io.github.sndnv.owe.api.system.SimulationSystem
import io.github.sndnv.owe.api.system.SystemView
import io.github.sndnv.owe.api.text.TextRef

import scala.collection.immutable.SortedMap
import scala.collection.mutable

final class BoroughModule extends GameModule {
  object Layers extends TileLayers {
    val soil: TileLayer.OfInt = intLayer("borough.soil")
  }

  abstract class Piece(typeName: String, typePhase: Phase, typePlacement: Placement)
      extends EntityType(name = typeName, phase = typePhase, placement = Some(typePlacement)) {
    override def update(context: EntityContext.Update): WakeRequest = WakeRequest.Never
  }

  private val tile = Placement.Variant(Footprint.rectangle(width = 1, height = 1))

  object Treasury extends EntityType("borough.treasury", Phase.Walkers) {
    val gold: Column.OfLong = longColumn("gold", ColumnWriter.Systems)

    override def update(context: EntityContext.Update): WakeRequest = WakeRequest.Never
  }

  object Road
      extends Piece(
        typeName = "borough.road",
        typePhase = Phase.Terrain,
        typePlacement = Placement(variants = Vector(tile), partial = Placement.Partial.Reject)
      )

  object Statue
      extends Piece(typeName = "borough.statue", typePhase = Phase.Buildings, typePlacement = Placement(variants = Vector(tile)))

  object Workshop
      extends Piece(
        typeName = "borough.workshop",
        typePhase = Phase.Buildings,
        typePlacement = Placement(
          variants = Vector(Placement.Variant(Footprint.rectangle(width = 2, height = 1), access = Vector(TileOffset(0, 1)))),
          orientations = Vector(Orientation.Rotated0, Orientation.Rotated90, Orientation.Mirrored0, Orientation.Rotated270),
          conditions = Condition.AllOf(
            Vector(
              Condition.Free(tiles = Condition.Tiles.Access, label = "access"),
              Condition.Layer(
                layer = "borough.soil",
                comparison = Condition.Comparison.GreaterOrEqual,
                value = "1",
                label = "soil"
              )
            )
          )
        )
      )

  object Hall
      extends Piece(
        typeName = "borough.hall",
        typePhase = Phase.Buildings,
        typePlacement = Placement(
          variants = Vector(
            Placement.Variant(
              Footprint.rectangle(width = 2, height = 2),
              slots = Vector(
                Placement.Slot(TileOffset(2, 0), Vector("borough.statue")),
                Placement.Slot(TileOffset(0, 2), Vector("borough.statue"))
              )
            )
          ),
          orientations = Vector(Orientation.Rotated0, Orientation.Rotated90),
          demolition = Placement.Demolition.Orphan
        )
      )

  object Gate
      extends Piece(
        typeName = "borough.gate",
        typePhase = Phase.Buildings,
        typePlacement = Placement(
          variants = Vector(tile.copy(slots = Vector(Placement.Slot(TileOffset(1, 0), Vector("borough.statue"))))),
          demolition = Placement.Demolition.Forbid
        )
      )

  object House
      extends Piece(
        typeName = "borough.house",
        typePhase = Phase.Buildings,
        typePlacement = Placement(
          variants = Vector(tile, Placement.Variant(Footprint.rectangle(width = 2, height = 1))),
          conditions = Condition.Custom(name = "borough.quota", label = "quota")
        )
      ) {
    override def update(context: EntityContext.Update): WakeRequest = {
      val placed = context.placementOf(context.self)
      val next = Tick(context.tick.value + 1L)
      if (placed.variant == 0 && context.tick.value % 6 == 4) context.grow(1)
      else if (placed.variant == 1 && context.tick.value % 6 == 1)
        context.split(
          variant = 0,
          parts = Vector(
            SplitPart(
              origin = TileCoordinate(x = placed.origin.x + 1, y = placed.origin.y),
              variant = 0,
              wake = WakeRequest.at(next),
              initializer = (_, _) => ()
            )
          )
        )((_, _) => ())
      WakeRequest.at(next)
    }
  }

  object Quota extends PlacementCondition {
    override val name: String = "borough.quota"
    override val cost: Condition.Cost = Condition.Cost.Custom

    override def check(view: SystemView, candidate: Candidate, planned: Vector[Candidate]): Boolean =
      planned.count(_.entityType eq House) < 2
  }

  object Treasurer extends PlacementHandler {
    override def validate(view: SystemView, plan: PlacementPlan): PlacementHandler.Verdict = {
      val price = plan.placements.size.toLong * BoroughModule.Prices(plan.entityType.name)
      if (view.get(Treasury.gold, treasury(view)) < price) PlacementHandler.Verdict.Rejected(BoroughModule.Refusal.Unaffordable)
      else PlacementHandler.Verdict.Approved(price)
    }

    override def initialize(context: SpawnContext, candidate: Candidate): Unit = ()

    override def apply(context: SystemView.Commit, plan: PlacementPlan, price: Long, placed: Vector[EntityId]): Unit =
      pay(context, -price)

    override def validate(view: SystemView, plan: DemolitionPlan): PlacementHandler.Verdict =
      PlacementHandler.Verdict.Approved(price = 0L)

    override def apply(context: SystemView.Commit, plan: DemolitionPlan, price: Long): Unit = ()

    override def validate(view: SystemView, plan: UndoPlan): PlacementHandler.Verdict =
      PlacementHandler.Verdict.Approved(price = plan.price)

    override def apply(context: SystemView.Commit, plan: UndoPlan, price: Long, restored: Vector[EntityId]): Unit =
      pay(context, price)

    private def pay(context: SystemView.Commit, amount: Long): Unit = {
      val id = treasury(context)
      context.set(column = Treasury.gold, entity = id, value = context.get(Treasury.gold, id) + amount)
    }

    private def treasury(view: SystemView): EntityId = {
      val found = mutable.ListBuffer.empty[EntityId]
      view.foreach(Treasury)(found += _)
      found.head
    }
  }

  override val id: ModuleId = ModuleId("borough")
  override val apiVersion: Int = EngineApi.Version
  override val schemaVersion: Int = 1
  override val behaviorVersion: Int = 1
  override val entityTypes: Seq[EntityType] = Seq(Treasury, Road, Statue, Workshop, Hall, Gate, House)
  override val tileLayers: Seq[TileLayer] = Layers.layers
  override val areaEffects: Seq[AreaEffect] = Seq.empty
  override val movementLayers: Seq[MovementLayer] = Seq.empty
  override val costProfiles: Seq[CostProfile] = Seq.empty
  override val transitions: Seq[Transition] = Seq.empty
  override val pathingSettings: PathingSettings = PathingSettings.Disabled
  override val placementConditions: Seq[PlacementCondition] = Seq(Quota)
  override val placementHandler: PlacementHandler = Treasurer
  override val undoSettings: UndoSettings = UndoSettings(window = 10L, depth = 10)
  override val systems: Seq[SimulationSystem[?]] = Seq.empty
  override val eventHandlers: Seq[EventHandler] = Seq.empty
  override val actionHandlers: Seq[ActionHandler] = Seq.empty
  override val randomPurposes: Seq[RandomPurpose] = Seq.empty
  override val migrations: Seq[ModuleMigration] = Seq.empty

  override def initialize(context: SystemView.Setup): Unit =
    context.spawn(Treasury, WakeRequest.Never)(_.set(Treasury.gold, BoroughModule.StartingGold)): Unit
}

object BoroughModule {
  enum Refusal extends Rejection {
    case Unaffordable

    override def text: TextRef = TextRef(key = "borough.rejection.unaffordable")
  }

  val StartingGold: Long = 200L

  val Prices: SortedMap[String, Long] = SortedMap(
    "borough.road" -> 1L,
    "borough.statue" -> 5L,
    "borough.workshop" -> 30L,
    "borough.hall" -> 50L,
    "borough.gate" -> 20L,
    "borough.house" -> 10L
  )
}
