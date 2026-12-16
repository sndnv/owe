package io.github.sndnv.owe.game.testbed.town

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

final class TownModule(parameters: TownParameters) extends GameModule {
  val types: TownTypes = TownTypes(parameters)
  val townSystems: TownSystems = TownSystems(types, parameters)
  val actions: TownActions = TownActions(types)

  override val id: ModuleId = TownModule.Id
  override val apiVersion: Int = EngineApi.Version
  override val schemaVersion: Int = 1
  override val behaviorVersion: Int = 1
  override val entityTypes: Seq[EntityType] = types.all
  override val tileLayers: Seq[TileLayer] = Seq.empty
  override val areaEffects: Seq[AreaEffect] = Seq(types.Appeal)
  override val movementLayers: Seq[MovementLayer] = Seq.empty
  override val costProfiles: Seq[CostProfile] = Seq.empty
  override val transitions: Seq[Transition] = Seq.empty
  override val pathingSettings: PathingSettings = PathingSettings.Disabled
  override val placementConditions: Seq[PlacementCondition] = Seq.empty
  override val placementHandler: PlacementHandler = PlacementHandler.Free
  override val undoSettings: UndoSettings = parameters.undo
  override val systems: Seq[SimulationSystem[?]] = Seq(townSystems.Dispatch, townSystems.Survey)
  override val eventHandlers: Seq[EventHandler] = Seq(townSystems.Recall)
  override val actionHandlers: Seq[ActionHandler] = actions.all
  override val randomPurposes: Seq[RandomPurpose] = TownPurposes.All
  override val migrations: Seq[ModuleMigration] = Seq.empty

  override def initialize(context: SystemView.Setup): Unit =
    context.spawn(types.Ledger, WakeRequest.at(Tick(context.tick.value + 1L)))(_ => ()): Unit
}

object TownModule {
  val Id: ModuleId = ModuleId("testbed-town")
}
