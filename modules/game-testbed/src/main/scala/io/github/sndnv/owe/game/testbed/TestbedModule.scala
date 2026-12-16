package io.github.sndnv.owe.game.testbed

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

final class TestbedModule(clusters: Int, parameters: TestbedParameters = TestbedParameters()) extends GameModule {
  require(clusters > 0, s"Clusters must be positive but [$clusters] provided")
  require(parameters.homesPerCluster > 0, s"Homes per cluster must be positive but [${parameters.homesPerCluster}] provided")

  val types: TestbedTypes = TestbedTypes(parameters)
  val testbedSystems: TestbedSystems = TestbedSystems(types, parameters)
  val actions: TestbedActions = TestbedActions(types, parameters)

  override val id: ModuleId = TestbedModule.Id
  override val apiVersion: Int = EngineApi.Version
  override val schemaVersion: Int = 1
  override val behaviorVersion: Int = 1
  override val entityTypes: Seq[EntityType] = types.all
  override val tileLayers: Seq[TileLayer] = Seq.empty
  override val areaEffects: Seq[AreaEffect] = Seq.empty
  override val movementLayers: Seq[MovementLayer] = Seq.empty
  override val costProfiles: Seq[CostProfile] = Seq.empty
  override val transitions: Seq[Transition] = Seq.empty
  override val pathingSettings: PathingSettings = PathingSettings.Disabled
  override val placementConditions: Seq[PlacementCondition] = Seq.empty
  override val placementHandler: PlacementHandler = PlacementHandler.Free
  override val undoSettings: UndoSettings = UndoSettings.Disabled
  override val systems: Seq[SimulationSystem[?]] = Seq(testbedSystems.Calendar, testbedSystems.Pricing, testbedSystems.Census)
  override val eventHandlers: Seq[EventHandler] = Seq(testbedSystems.Statistics)
  override val actionHandlers: Seq[ActionHandler] = actions.all
  override val randomPurposes: Seq[RandomPurpose] = TestbedPurposes.All
  override val migrations: Seq[ModuleMigration] = Seq.empty

  override def initialize(context: SystemView.Setup): Unit = {
    val city = context.spawn(types.City, WakeRequest.Never)(_ => ())
    (0 until clusters).foreach(_ => types.cluster(context = context, city = city, homes = parameters.homesPerCluster))
  }
}

object TestbedModule {
  val Id: ModuleId = ModuleId("testbed")
}
