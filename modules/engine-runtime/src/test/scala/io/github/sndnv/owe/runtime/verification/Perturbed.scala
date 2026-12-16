package io.github.sndnv.owe.runtime.verification

import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.effect.AreaEffect
import io.github.sndnv.owe.api.entity.EntityType
import io.github.sndnv.owe.api.event.EventHandler
import io.github.sndnv.owe.api.input.ActionHandler
import io.github.sndnv.owe.api.map.TileLayer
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
import io.github.sndnv.owe.api.system.SystemStage
import io.github.sndnv.owe.api.system.SystemView
import io.github.sndnv.owe.game.testbed.TestbedModule

final class Perturbed(base: TestbedModule, at: Tick, behavior: Option[Int] = None) extends GameModule {
  object Perturb extends SimulationSystem[Unit](name = "perturb", stage = SystemStage.End, cadence = 1L, offset = 0L) {
    override def compute(context: SystemView.Compute): Unit = ()

    override def commit(context: SystemView.Commit, result: Unit): Unit =
      if (context.tick == at)
        context.foreach(base.types.City) { city =>
          context.set(
            column = base.types.City.treasury,
            entity = city,
            value = context.get(base.types.City.treasury, city) + 1L
          )
        }
  }

  override val id: ModuleId = base.id
  override val apiVersion: Int = base.apiVersion
  override val schemaVersion: Int = base.schemaVersion
  override val behaviorVersion: Int = behavior.getOrElse(base.behaviorVersion)
  override val entityTypes: Seq[EntityType] = base.entityTypes
  override val tileLayers: Seq[TileLayer] = base.tileLayers
  override val areaEffects: Seq[AreaEffect] = base.areaEffects
  override val movementLayers: Seq[MovementLayer] = base.movementLayers
  override val costProfiles: Seq[CostProfile] = base.costProfiles
  override val transitions: Seq[Transition] = base.transitions
  override val pathingSettings: PathingSettings = base.pathingSettings
  override val placementConditions: Seq[PlacementCondition] = base.placementConditions
  override val placementHandler: PlacementHandler = base.placementHandler
  override val undoSettings: UndoSettings = base.undoSettings
  override val systems: Seq[SimulationSystem[?]] = base.systems :+ Perturb
  override val eventHandlers: Seq[EventHandler] = base.eventHandlers
  override val actionHandlers: Seq[ActionHandler] = base.actionHandlers
  override val randomPurposes: Seq[RandomPurpose] = base.randomPurposes
  override val migrations: Seq[ModuleMigration] = base.migrations

  override def initialize(context: SystemView.Setup): Unit = base.initialize(context)
}
