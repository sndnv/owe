package io.github.sndnv.owe.runtime.save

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
import io.github.sndnv.owe.api.map.TileLayers
import io.github.sndnv.owe.api.map.TileOffset
import io.github.sndnv.owe.api.module.EngineApi
import io.github.sndnv.owe.api.module.GameModule
import io.github.sndnv.owe.api.module.ModuleId
import io.github.sndnv.owe.api.module.migration.ColumnState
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
import io.github.sndnv.owe.api.system.SystemStage
import io.github.sndnv.owe.api.system.SystemView
import io.github.sndnv.owe.simulation.map.MapContent

final class Trails extends GameModule {
  object Ground extends TileLayers {
    val terrain: TileLayer.OfInt = intLayer("trails.terrain")
  }

  val Land: MovementLayer = MovementLayer(
    name = "trails.land",
    kind = MovementLayer.Kind.Grid,
    classes = Vector("grass", "mud", "paved"),
    terrain = Some(Ground.terrain)
  )
  val Path: MovementLayer = MovementLayer(name = "trails.path", kind = MovementLayer.Kind.Network, classes = Vector("track"))
  val Stile: Transition = Transition(name = "trails.stile", from = Path.name, to = Land.name, cost = 64)
  val Hiker: CostProfile = CostProfile(
    name = "trails.hiker",
    layers = Vector(
      CostProfile.Layer(layer = Land.name, weights = Vector(CostProfile.Weight("grass", 2), CostProfile.Weight("paved", 1))),
      CostProfile.Layer(layer = Path.name, weights = Vector(CostProfile.Weight("track", 1)))
    ),
    transitions = Vector(Stile.name)
  )

  abstract class Feature(typeName: String, variant: Placement.Variant, surfaces: Vector[Placement.Surface])
      extends EntityType(
        name = typeName,
        phase = Phase.Terrain,
        placement = Some(Placement(variants = Vector(variant), surfaces = surfaces))
      ) {
    override def update(context: EntityContext.Update): WakeRequest = WakeRequest.Never
  }

  object Track
      extends Feature(
        typeName = "trails.track",
        variant = Placement.Variant(Footprint.rectangle(width = 1, height = 1)),
        surfaces = Vector(Placement.Surface(Path.name, "track"), Placement.Surface(Land.name, "paved"))
      )

  object Gap
      extends Feature(
        typeName = "trails.gap",
        variant = Placement.Variant(
          footprint = Footprint.rectangle(width = 1, height = 1),
          passages = Vector(Placement.Passage(Stile.name, TileOffset(0, 0)))
        ),
        surfaces = Vector(Placement.Surface(Path.name, "track"), Placement.Surface(Land.name, "paved"))
      )

  object Hut
      extends Feature(
        typeName = "trails.hut",
        variant = Placement.Variant(Footprint.rectangle(width = 2, height = 2)),
        surfaces = Vector.empty
      )

  object Rain extends SimulationSystem[Unit](name = "trails.rain", stage = SystemStage.End, cadence = 4L, offset = 2L) {
    override def compute(context: SystemView.Compute): Unit = ()

    override def commit(context: SystemView.Commit, result: Unit): Unit =
      context.mapSize.foreach { size =>
        val step = context.tick.value.toInt
        context.set(
          layer = Ground.terrain,
          tile = TileCoordinate(x = (step * 3) % size.width, y = (step * 5) % size.height),
          value = step % 4
        )
        context.setHeight(TileCoordinate(x = (step * 7) % size.width, y = (step * 2) % size.height), step % 3)
      }
  }

  override val id: ModuleId = ModuleId("trails")
  override val apiVersion: Int = EngineApi.Version
  override val schemaVersion: Int = 1
  override val behaviorVersion: Int = 1
  override val entityTypes: Seq[EntityType] = Seq(Track, Gap, Hut)
  override val tileLayers: Seq[TileLayer] = Ground.layers
  override val areaEffects: Seq[AreaEffect] = Seq.empty
  override val movementLayers: Seq[MovementLayer] = Seq(Land, Path)
  override val costProfiles: Seq[CostProfile] = Seq(Hiker)
  override val transitions: Seq[Transition] = Seq(Stile)
  override val pathingSettings: PathingSettings = PathingSettings.Disabled
  override val placementConditions: Seq[PlacementCondition] = Seq.empty
  override val placementHandler: PlacementHandler = PlacementHandler.Free
  override val undoSettings: UndoSettings = UndoSettings.Disabled
  override val systems: Seq[SimulationSystem[?]] = Seq(Rain)
  override val eventHandlers: Seq[EventHandler] = Seq.empty
  override val actionHandlers: Seq[ActionHandler] = Seq.empty
  override val randomPurposes: Seq[RandomPurpose] = Seq.empty
  override val migrations: Seq[ModuleMigration] = Seq.empty

  override def initialize(context: SystemView.Setup): Unit = ()
}

object Trails {
  val Size: MapSize = MapSize(width = 20, height = 18)

  val Terrain: MapContent = {
    def structure(entityType: String, x: Int, y: Int): MapContent.Structure =
      MapContent.Structure(
        entityType = entityType,
        origin = TileCoordinate(x = x, y = y),
        orientation = Orientation.Rotated0,
        variant = 0,
        faction = FactionId.Empty
      )
    MapContent
      .generate(Size)(tile => (tile.x * tile.y) % 3)
      .copy(
        layers = Vector(ColumnState.IntValues("trails.terrain", MapContent.rowMajor(Size).map(tile => (tile.x + tile.y) % 3))),
        structures = (2 until 18).toVector.map(x => structure(entityType = "trails.track", x = x, y = 4)) ++ Vector(
          structure(entityType = "trails.gap", x = 18, y = 4),
          structure(entityType = "trails.hut", x = 15, y = 12)
        )
      )
  }
}
