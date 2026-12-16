package io.github.sndnv.owe.runtime.save

import io.github.sndnv.owe.api.core.FactionId
import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.effect.AreaEffect
import io.github.sndnv.owe.api.entity.EntityContext
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.entity.EntityType
import io.github.sndnv.owe.api.entity.Phase
import io.github.sndnv.owe.api.entity.WakeRequest
import io.github.sndnv.owe.api.entity.column.Column
import io.github.sndnv.owe.api.event.EventHandler
import io.github.sndnv.owe.api.input.ActionHandler
import io.github.sndnv.owe.api.map.Distance
import io.github.sndnv.owe.api.map.Footprint
import io.github.sndnv.owe.api.map.MapSize
import io.github.sndnv.owe.api.map.Orientation
import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.api.map.TileLayer
import io.github.sndnv.owe.api.map.TileLayers
import io.github.sndnv.owe.api.map.TileRectangle
import io.github.sndnv.owe.api.module.EngineApi
import io.github.sndnv.owe.api.module.GameModule
import io.github.sndnv.owe.api.module.ModuleId
import io.github.sndnv.owe.api.module.migration.ColumnState
import io.github.sndnv.owe.api.module.migration.ModuleMigration
import io.github.sndnv.owe.api.movement.CostProfile
import io.github.sndnv.owe.api.movement.Goal
import io.github.sndnv.owe.api.movement.Hub
import io.github.sndnv.owe.api.movement.Movement
import io.github.sndnv.owe.api.movement.MovementLayer
import io.github.sndnv.owe.api.movement.MovementStatus
import io.github.sndnv.owe.api.movement.PathingSettings
import io.github.sndnv.owe.api.movement.Roaming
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

final class Rovers extends GameModule {
  object Ground extends TileLayers {
    val grass: TileLayer.OfInt = intLayer("rovers.ground")
  }

  val Track: MovementLayer = MovementLayer(name = "rovers.track", kind = MovementLayer.Kind.Network, classes = Vector("rail"))
  val Meadow: MovementLayer =
    MovementLayer(name = "rovers.meadow", kind = MovementLayer.Kind.Grid, classes = Vector("grass"), terrain = Some(Ground.grass))
  val Grazing: CostProfile = CostProfile(
    name = "rovers.roaming",
    layers = Vector(CostProfile.Layer(layer = Meadow.name, weights = Vector(CostProfile.Weight("grass", 1))))
  )
  val Riding: CostProfile = CostProfile(
    name = "rovers.riding",
    layers = Vector(CostProfile.Layer(layer = Track.name, weights = Vector(CostProfile.Weight("rail", 1))))
  )

  abstract class Placed(typeName: String, typePhase: Phase, typePlacement: Placement)
      extends EntityType(name = typeName, phase = typePhase, placement = Some(typePlacement)) {
    override def update(context: EntityContext.Update): WakeRequest = WakeRequest.Never
  }

  object Rail
      extends Placed(
        typeName = "rovers.rail",
        typePhase = Phase.Terrain,
        typePlacement = Placement(
          variants = Vector(Placement.Variant(Footprint.rectangle(width = 1, height = 1))),
          surfaces = Vector(Placement.Surface(Track.name, "rail"), Placement.Surface(Meadow.name, "grass"))
        )
      )

  object Shed
      extends Placed(
        typeName = "rovers.shed",
        typePhase = Phase.Buildings,
        typePlacement = Placement(
          variants = Vector(Placement.Variant(Footprint.rectangle(width = 1, height = 1))),
          surfaces = Vector(Placement.Surface(Meadow.name, "grass")),
          attachment = Some(Placement.Attachment(layer = Track.name, distance = 1, metric = Distance.Manhattan))
        )
      ) {
    override def update(context: EntityContext.Update): WakeRequest = {
      Hub.Direction.values.foreach(direction =>
        context.declareHub(layer = Track.name, profile = Riding.name, direction = direction)
      )
      WakeRequest.Never
    }
  }

  abstract class Mobile(typeName: String, val home: MovementLayer, profile: CostProfile, speed: Int)
      extends EntityType(
        name = typeName,
        phase = Phase.Walkers,
        movement = Some(Movement(profile = profile.name, speed = speed))
      ) {
    val number: Column.OfInt = intColumn("number")

    override def update(context: EntityContext.Update): WakeRequest = {
      val index = context.get(number)
      val kind = if (home == Track) Rovers.Kinds else index % Rovers.Kinds
      val start = Rovers.startOf(number = index, kind = kind)
      val tick = context.tick.value
      val due = tick == start || (kind == 1 && (tick - start) % Rovers.Period == 0L)
      if (due) {
        val sheds = Vector.newBuilder[EntityId]
        context.foreach(Shed, Rovers.Size.bounds)(sheds += _)
        val goal = kind match {
          case 1 =>
            Some(
              Goal.ToTile(
                layer = home.name,
                tile = TileCoordinate(x = (index * 7 + tick.toInt) % 20, y = (index + tick.toInt) % 12)
              )
            )
          case 2 => Some(Goal.ToEntity(sheds.result().head))
          case 3 => Some(Goal.BestOf(candidates = sheds.result(), maxCost = Long.MaxValue))
          case 4 => Some(Goal.ToTile(layer = home.name, tile = context.locationOf(context.self).tile))
          case 5 => Some(Goal.ToEntity(sheds.result().last))
          case 0 => None
          case _ => Some(Goal.ToTile(layer = home.name, tile = TileCoordinate(x = 15, y = 9)))
        }
        goal.foreach(found => context.route(goal = found, priority = index % 3, shared = kind == 1))
      }
      if (kind == 1) WakeRequest.at(Tick(start + Rovers.Period * ((tick - start) / Rovers.Period + 1L))) else WakeRequest.Never
    }
  }

  object Rover extends Mobile(typeName = "rovers.rover", home = Meadow, profile = Grazing, speed = 97)

  object Trolley extends Mobile(typeName = "rovers.trolley", home = Track, profile = Riding, speed = 300)

  object Drifter
      extends EntityType(
        name = "rovers.drifter",
        phase = Phase.Walkers,
        movement = Some(Movement(profile = Riding.name, speed = 300))
      ) {
    val number: Column.OfInt = intColumn("number")

    override def update(context: EntityContext.Update): WakeRequest = {
      if (context.statusOf(context.self) == MovementStatus.Idle) {
        val sheds = Vector.newBuilder[EntityId]
        context.foreach(Shed, Rovers.Size.bounds)(sheds += _)
        context.roam(
          roaming = Roaming(
            layer = Track.name,
            shortDistance = 30,
            longDistance = 40,
            longWalk = Roaming.LongWalk.Every(2),
            directions = Vector(Roaming.Direction.East, Roaming.Direction.West),
            junctionChoice = Roaming.JunctionChoice.values(context.get(number))
          ),
          home = sheds.result().head,
          priority = 1
        )
      }
      WakeRequest.Never
    }
  }

  abstract class Occupying(typeName: String, limit: Int)
      extends EntityType(
        name = typeName,
        phase = Phase.Walkers,
        movement = Some(Movement(profile = Riding.name, speed = 64, occupancy = Some(Movement.Occupancy(blockedLimit = limit))))
      ) {
    val heading: Column.OfInt = intColumn("heading")

    override def update(context: EntityContext.Update): WakeRequest = {
      val found = context.get(heading)
      if (context.statusOf(context.self) == MovementStatus.Idle && found > 0) {
        val sheds = Vector.newBuilder[EntityId]
        context.foreach(Shed, Rovers.Size.bounds)(sheds += _)
        context.roam(
          roaming = Roaming(
            layer = Track.name,
            shortDistance = 30,
            longDistance = 40,
            longWalk = Roaming.LongWalk.Every(2),
            directions = Vector(Roaming.Direction.values(found - 1)),
            junctionChoice = Roaming.JunctionChoice.Uniform
          ),
          home = sheds.result().head,
          priority = 1
        )
      }
      WakeRequest.Never
    }
  }

  object Porter extends Occupying(typeName = "rovers.porter", limit = 2)

  object Queuer extends Occupying(typeName = "rovers.queuer", limit = 100)

  object Closure
      extends SimulationSystem[Unit](name = "rovers.closure", stage = SystemStage.AfterWalkers, cadence = 1L, offset = 0L) {
    override def compute(context: SystemView.Compute): Unit = ()

    override def commit(context: SystemView.Commit, result: Unit): Unit =
      if (context.tick == Tick(Rovers.Closing) && context.mapSize.isDefined) {
        val sheds = Vector.newBuilder[EntityId]
        context.foreach(Shed)(sheds += _)
        context.despawn(sheds.result().last)
      } else if (context.tick == Tick(Rovers.Closing + 1L) && context.mapSize.isDefined) {
        val rails = Vector.newBuilder[EntityId]
        context.foreach(Rail, TileRectangle(origin = TileCoordinate(x = 1, y = 2), width = 1, height = 1))(rails += _)
        rails.result().foreach(context.despawn)
      }
  }

  override val id: ModuleId = ModuleId("rovers")
  override val apiVersion: Int = EngineApi.Version
  override val schemaVersion: Int = 1
  override val behaviorVersion: Int = 1
  override val entityTypes: Seq[EntityType] = Seq(Rail, Shed, Rover, Trolley, Drifter, Porter, Queuer)
  override val tileLayers: Seq[TileLayer] = Ground.layers
  override val areaEffects: Seq[AreaEffect] = Seq.empty
  override val movementLayers: Seq[MovementLayer] = Seq(Track, Meadow)
  override val costProfiles: Seq[CostProfile] = Seq(Grazing, Riding)
  override val transitions: Seq[Transition] = Seq.empty
  override val pathingSettings: PathingSettings = PathingSettings(budget = 1)
  override val placementConditions: Seq[PlacementCondition] = Seq.empty
  override val placementHandler: PlacementHandler = PlacementHandler.Free
  override val undoSettings: UndoSettings = UndoSettings.Disabled
  override val systems: Seq[SimulationSystem[?]] = Seq(Closure)
  override val eventHandlers: Seq[EventHandler] = Seq.empty
  override val actionHandlers: Seq[ActionHandler] = Seq.empty
  override val randomPurposes: Seq[RandomPurpose] = Seq.empty
  override val migrations: Seq[ModuleMigration] = Seq.empty

  override def initialize(context: SystemView.Setup): Unit =
    if (context.mapSize.isDefined) {
      val walkers = (0 until 12).map(x => (Rover, TileCoordinate(x = x, y = 8))) ++
        Vector((Trolley, TileCoordinate(x = 1, y = 2)), (Trolley, TileCoordinate(x = 6, y = 2)))
      walkers.zipWithIndex.foreach { case ((mobile, tile), number) =>
        val kind = if (mobile.home == Track) Rovers.Kinds else number % Rovers.Kinds
        context.spawn(mobile, WakeRequest.at(Tick(Rovers.startOf(number = number, kind = kind)))) { spawned =>
          spawned.locate(layer = mobile.home.name, tile = tile)
          spawned.set(mobile.number, number)
        }: Unit
      }
      Vector(5, 7).zipWithIndex.foreach { (x, number) =>
        context.spawn(Drifter, WakeRequest.at(Tick(0L))) { spawned =>
          spawned.locate(layer = Track.name, tile = TileCoordinate(x = x, y = 2))
          spawned.set(Drifter.number, number)
        }: Unit
      }
      Vector(
        (Porter, 8, None),
        (Porter, 7, Some(Roaming.Direction.East)),
        (Queuer, 9, Some(Roaming.Direction.West)),
        (Porter, 3, Some(Roaming.Direction.West))
      ).foreach { (occupying, x, heading) =>
        context.spawn(occupying, WakeRequest.at(Tick(0L))) { spawned =>
          spawned.locate(layer = Track.name, tile = TileCoordinate(x = x, y = 2))
          spawned.set(occupying.heading, heading.fold(0)(_.ordinal + 1))
        }: Unit
      }
    }
}

object Rovers {
  val Size: MapSize = MapSize(width = 20, height = 12)

  val Kinds: Int = 6

  val Period: Long = 5L

  val Closing: Long = 2L

  def startOf(number: Int, kind: Int): Long =
    if (kind == 5) Closing else (number % 3).toLong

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
      .flat(Size)
      .copy(
        layers = Vector(ColumnState.IntValues("rovers.ground", MapContent.rowMajor(Size).map(_ => 1))),
        structures = (1 to 10).toVector.map(x => structure(entityType = "rovers.rail", x = x, y = 2)) ++ Vector(
          structure(entityType = "rovers.shed", x = 4, y = 3),
          structure(entityType = "rovers.shed", x = 8, y = 3)
        )
      )
  }
}
