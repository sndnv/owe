package io.github.sndnv.owe.runtime.verification

import io.github.sndnv.owe.api.core.FactionId
import io.github.sndnv.owe.api.effect.AreaEffect
import io.github.sndnv.owe.api.entity.EntityContext
import io.github.sndnv.owe.api.entity.EntityType
import io.github.sndnv.owe.api.entity.Phase
import io.github.sndnv.owe.api.entity.WakeRequest
import io.github.sndnv.owe.api.event.EventHandler
import io.github.sndnv.owe.api.input.ActionHandler
import io.github.sndnv.owe.api.map.Footprint
import io.github.sndnv.owe.api.map.MapSize
import io.github.sndnv.owe.api.map.Orientation
import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.api.map.TileLayer
import io.github.sndnv.owe.api.module.EngineApi
import io.github.sndnv.owe.api.module.GameModule
import io.github.sndnv.owe.api.module.ModuleId
import io.github.sndnv.owe.api.module.migration.EntityTypeState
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

final class Sheds(shedWidth: Int = 1, schema: Int = 1) extends GameModule {
  object Shed
      extends EntityType(
        name = "sheds.shed",
        phase = Phase.Buildings,
        placement = Some(Placement(Vector(Placement.Variant(Footprint.rectangle(width = shedWidth, height = 1)))))
      ) {
    override def update(context: EntityContext.Update): WakeRequest = WakeRequest.Never
  }

  override val id: ModuleId = ModuleId("sheds")
  override val apiVersion: Int = EngineApi.Version
  override val schemaVersion: Int = schema
  override val behaviorVersion: Int = 1
  override val entityTypes: Seq[EntityType] = Seq(Shed)
  override val tileLayers: Seq[TileLayer] = Seq.empty
  override val areaEffects: Seq[AreaEffect] = Seq.empty
  override val movementLayers: Seq[MovementLayer] = Seq.empty
  override val costProfiles: Seq[CostProfile] = Seq.empty
  override val transitions: Seq[Transition] = Seq.empty
  override val pathingSettings: PathingSettings = PathingSettings.Disabled
  override val placementConditions: Seq[PlacementCondition] = Seq.empty
  override val placementHandler: PlacementHandler = PlacementHandler.Free
  override val undoSettings: UndoSettings = UndoSettings(window = 10L, depth = 5)
  override val systems: Seq[SimulationSystem[?]] = Seq.empty
  override val eventHandlers: Seq[EventHandler] = Seq.empty
  override val actionHandlers: Seq[ActionHandler] = Seq.empty
  override val randomPurposes: Seq[RandomPurpose] = Seq.empty
  override val migrations: Seq[ModuleMigration] = Seq(Sheds.Unchanged).filter(_.fromSchema < schema)

  override def initialize(context: SystemView.Setup): Unit = ()
}

object Sheds {
  object Unchanged extends ModuleMigration {
    override val fromSchema: Int = 1

    override def migrate(entityTypes: Vector[EntityTypeState]): Vector[EntityTypeState] = entityTypes
  }

  val Yard: MapContent = MapContent
    .flat(MapSize(width = 8, height = 8))
    .copy(structures =
      Vector(
        MapContent.Structure(
          entityType = "sheds.shed",
          origin = TileCoordinate(x = 1, y = 1),
          orientation = Orientation.Rotated0,
          variant = 0,
          faction = FactionId(2)
        ),
        MapContent.Structure(
          entityType = "sheds.shed",
          origin = TileCoordinate(x = 4, y = 4),
          orientation = Orientation.Rotated0,
          variant = 0,
          faction = FactionId.Empty
        )
      )
    )
}
