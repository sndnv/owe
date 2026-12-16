package io.github.sndnv.owe.runtime.save

import io.github.sndnv.owe.api.core.Fixed
import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.effect.AreaEffect
import io.github.sndnv.owe.api.entity.EntityContext
import io.github.sndnv.owe.api.entity.EntityType
import io.github.sndnv.owe.api.entity.Phase
import io.github.sndnv.owe.api.entity.WakeRequest
import io.github.sndnv.owe.api.entity.column.Column
import io.github.sndnv.owe.api.event.EventHandler
import io.github.sndnv.owe.api.input.ActionHandler
import io.github.sndnv.owe.api.map.MapSize
import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.api.map.TileLayer
import io.github.sndnv.owe.api.map.TileLayers
import io.github.sndnv.owe.api.module.EngineApi
import io.github.sndnv.owe.api.module.GameModule
import io.github.sndnv.owe.api.module.ModuleId
import io.github.sndnv.owe.api.module.migration.ColumnState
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
import io.github.sndnv.owe.simulation.map.MapContent

final class Plots extends GameModule {
  object Land extends TileLayers {
    val fertility: TileLayer.OfInt = intLayer("plots.fertility")
    val growth: TileLayer.OfFixed = fixedLayer("plots.growth")
    val harvested: TileLayer.OfLong = longLayer("plots.harvested")
    val tended: TileLayer.OfTick = tickLayer("plots.tended")
    val keeper: TileLayer.OfEntityId = entityLayer("plots.keeper")
    val fallow: TileLayer.OfBoolean = booleanLayer("plots.fallow")
  }

  object Farmer extends EntityType(name = "plots.farmer", phase = Phase.Buildings) {
    val plot: Column.OfInt = intColumn("plot")
    val harvest: Column.OfLong = longColumn("harvest")

    override def update(context: EntityContext.Update): WakeRequest = {
      context.mapSize.foreach { size =>
        val tile = Plots.tileOf(context.get(plot), size)
        if (!context.get(Land.fallow, tile))
          context.set(harvest, context.get(harvest) + context.get(Land.fertility, tile) + context.height(tile))
      }
      WakeRequest.at(Tick(context.tick.value + 2L))
    }
  }

  object Seasons extends SimulationSystem[Unit](name = "plots.seasons", stage = SystemStage.End, cadence = 3L, offset = 0L) {
    override def compute(context: SystemView.Compute): Unit = ()

    override def commit(context: SystemView.Commit, result: Unit): Unit =
      context.mapSize.foreach { size =>
        context.foreach(Farmer) { farmer =>
          val tile = Plots.tileOf(context.get(Farmer.plot, farmer), size)
          context.set(layer = Land.fertility, tile = tile, value = context.get(Land.fertility, tile) + 1)
          context.set(layer = Land.growth, tile = tile, value = context.get(Land.growth, tile) + Fixed.ratio(1, 4))
          context.set(layer = Land.harvested, tile = tile, value = context.get(Farmer.harvest, farmer))
          context.set(layer = Land.tended, tile = tile, value = context.tick)
          context.set(layer = Land.keeper, tile = tile, value = farmer)
          context.set(layer = Land.fallow, tile = tile, value = !context.get(Land.fallow, tile))
        }
      }
  }

  override val id: ModuleId = ModuleId("plots")
  override val apiVersion: Int = EngineApi.Version
  override val schemaVersion: Int = 1
  override val behaviorVersion: Int = 1
  override val entityTypes: Seq[EntityType] = Seq(Farmer)
  override val tileLayers: Seq[TileLayer] = Land.layers
  override val areaEffects: Seq[AreaEffect] = Seq.empty
  override val movementLayers: Seq[MovementLayer] = Seq.empty
  override val costProfiles: Seq[CostProfile] = Seq.empty
  override val transitions: Seq[Transition] = Seq.empty
  override val pathingSettings: PathingSettings = PathingSettings.Disabled
  override val placementConditions: Seq[PlacementCondition] = Seq.empty
  override val placementHandler: PlacementHandler = PlacementHandler.Free
  override val undoSettings: UndoSettings = UndoSettings.Disabled
  override val systems: Seq[SimulationSystem[?]] = Seq(Seasons)
  override val eventHandlers: Seq[EventHandler] = Seq.empty
  override val actionHandlers: Seq[ActionHandler] = Seq.empty
  override val randomPurposes: Seq[RandomPurpose] = Seq.empty
  override val migrations: Seq[ModuleMigration] = Seq.empty

  override def initialize(context: SystemView.Setup): Unit = {
    Seq(0, 19, 37, 341, 359).foreach { plot =>
      context.spawn(Farmer, WakeRequest.at(Tick(1L)))(_.set(Farmer.plot, plot)): Unit
    }
    context.mapSize.foreach { size =>
      context.setHeight(Plots.tileOf(19, size), 2)
      context.setHeight(Plots.tileOf(341, size), -1)
      context.set(layer = Land.fertility, tile = Plots.tileOf(37, size), value = 5)
      context.set(layer = Land.fallow, tile = Plots.tileOf(359, size), value = true)
    }
  }
}

object Plots {
  val Size: MapSize = MapSize(width = 20, height = 18)

  val Terrain: MapContent = {
    val tiles = MapContent.rowMajor(Size)
    MapContent
      .generate(Size)(tile => (tile.x + tile.y) % 4 - 1)
      .copy(layers =
        Vector(
          ColumnState.IntValues("plots.fertility", tiles.map(_.x % 3)),
          ColumnState.BooleanValues("plots.fallow", tiles.map(_.y == 0))
        )
      )
  }

  def tileOf(plot: Int, size: MapSize): TileCoordinate =
    TileCoordinate(x = plot % size.width, y = plot / size.width)
}
