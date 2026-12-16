package io.github.sndnv.owe.game.testbed.transit

import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.effect.AreaEffect
import io.github.sndnv.owe.api.entity.EntityType
import io.github.sndnv.owe.api.entity.WakeRequest
import io.github.sndnv.owe.api.event.EventHandler
import io.github.sndnv.owe.api.input.ActionHandler
import io.github.sndnv.owe.api.map.TileLayer
import io.github.sndnv.owe.api.module.EngineApi
import io.github.sndnv.owe.api.module.GameModule
import io.github.sndnv.owe.api.module.ModuleId
import io.github.sndnv.owe.api.module.migration.ModuleMigration
import io.github.sndnv.owe.api.movement.CostProfile
import io.github.sndnv.owe.api.movement.MovementLayer
import io.github.sndnv.owe.api.movement.PathingSettings
import io.github.sndnv.owe.api.movement.Transition
import io.github.sndnv.owe.api.placement.PlacementCondition
import io.github.sndnv.owe.api.placement.PlacementHandler
import io.github.sndnv.owe.api.placement.UndoSettings
import io.github.sndnv.owe.api.random.RandomPurpose
import io.github.sndnv.owe.api.system.SimulationSystem
import io.github.sndnv.owe.api.system.SystemView

final class TransitModule(parameters: TransitParameters) extends GameModule {
  val types: TransitTypes = TransitTypes(parameters)
  val transitSystems: TransitSystems = TransitSystems(types, parameters)

  override val id: ModuleId = TransitModule.Id
  override val apiVersion: Int = EngineApi.Version
  override val schemaVersion: Int = 1
  override val behaviorVersion: Int = 1
  override val entityTypes: Seq[EntityType] = types.all
  override val tileLayers: Seq[TileLayer] = TransitLayers.layers
  override val areaEffects: Seq[AreaEffect] = Seq.empty
  override val movementLayers: Seq[MovementLayer] = TransitLayers.movement
  override val costProfiles: Seq[CostProfile] = parameters.profiles
  override val transitions: Seq[Transition] = parameters.transitions
  override val pathingSettings: PathingSettings = parameters.pathing
  override val placementConditions: Seq[PlacementCondition] = Seq.empty
  override val placementHandler: PlacementHandler = PlacementHandler.Free
  override val undoSettings: UndoSettings = UndoSettings.Disabled
  override val systems: Seq[SimulationSystem[?]] =
    Seq(transitSystems.Watch, transitSystems.Festival, transitSystems.Census)
  override val eventHandlers: Seq[EventHandler] = Seq(transitSystems.Tally)
  override val actionHandlers: Seq[ActionHandler] = Seq.empty
  override val randomPurposes: Seq[RandomPurpose] = TransitPurposes.All
  override val migrations: Seq[ModuleMigration] = Seq.empty

  override def initialize(context: SystemView.Setup): Unit =
    context.spawn(types.Ledger, WakeRequest.at(Tick(context.tick.value + 1L)))(_ => ()): Unit
}

object TransitModule {
  val Id: ModuleId = ModuleId("testbed-transit")
}
