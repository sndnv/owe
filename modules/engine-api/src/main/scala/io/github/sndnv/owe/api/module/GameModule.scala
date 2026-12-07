package io.github.sndnv.owe.api.module

import io.github.sndnv.owe.api.effect.AreaEffect
import io.github.sndnv.owe.api.entity.EntityType
import io.github.sndnv.owe.api.event.EventHandler
import io.github.sndnv.owe.api.input.ActionHandler
import io.github.sndnv.owe.api.map.TileLayer
import io.github.sndnv.owe.api.module.migration.ModuleMigration
import io.github.sndnv.owe.api.placement.PlacementCondition
import io.github.sndnv.owe.api.placement.PlacementHandler
import io.github.sndnv.owe.api.placement.UndoSettings
import io.github.sndnv.owe.api.random.RandomPurpose
import io.github.sndnv.owe.api.system.SimulationSystem
import io.github.sndnv.owe.api.system.SystemView

trait GameModule {
  def id: ModuleId
  def apiVersion: Int
  def schemaVersion: Int
  def behaviorVersion: Int
  def entityTypes: Seq[EntityType]
  def tileLayers: Seq[TileLayer]
  def areaEffects: Seq[AreaEffect]
  def placementConditions: Seq[PlacementCondition]
  def placementHandler: PlacementHandler
  def undoSettings: UndoSettings
  def systems: Seq[SimulationSystem[?]]
  def eventHandlers: Seq[EventHandler]
  def actionHandlers: Seq[ActionHandler]
  def randomPurposes: Seq[RandomPurpose]
  def migrations: Seq[ModuleMigration]

  def initialize(context: SystemView.Setup): Unit
}
