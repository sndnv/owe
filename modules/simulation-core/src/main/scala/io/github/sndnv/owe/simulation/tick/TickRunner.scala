package io.github.sndnv.owe.simulation.tick

import io.github.sndnv.owe.api.core.FactionId
import io.github.sndnv.owe.api.core.SpaceId
import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.effect.AreaEffect
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.entity.EntityType
import io.github.sndnv.owe.api.entity.Phase
import io.github.sndnv.owe.api.entity.SpawnContext
import io.github.sndnv.owe.api.entity.WakeRequest
import io.github.sndnv.owe.api.event.Event
import io.github.sndnv.owe.api.event.EventHandler
import io.github.sndnv.owe.api.input.ActionHandler
import io.github.sndnv.owe.api.input.Command
import io.github.sndnv.owe.api.input.CoreAction
import io.github.sndnv.owe.api.input.InputAction
import io.github.sndnv.owe.api.input.Outcome
import io.github.sndnv.owe.api.input.PlayerId
import io.github.sndnv.owe.api.input.Rejection
import io.github.sndnv.owe.api.input.Routing
import io.github.sndnv.owe.api.map.MapSize
import io.github.sndnv.owe.api.map.Orientation
import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.api.map.TileLayer
import io.github.sndnv.owe.api.map.TileRectangle
import io.github.sndnv.owe.api.module.migration.EntityTypeState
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
import io.github.sndnv.owe.api.placement.ProbeResult
import io.github.sndnv.owe.api.placement.UndoPlan
import io.github.sndnv.owe.api.placement.UndoSettings
import io.github.sndnv.owe.api.random.RandomPurpose
import io.github.sndnv.owe.api.system.SimulationSystem
import io.github.sndnv.owe.api.system.SystemStage
import io.github.sndnv.owe.api.system.SystemView
import io.github.sndnv.owe.simulation.context.BoundCommitContext
import io.github.sndnv.owe.simulation.context.BoundComputeContext
import io.github.sndnv.owe.simulation.context.BoundReadContext
import io.github.sndnv.owe.simulation.context.BoundReceiveContext
import io.github.sndnv.owe.simulation.context.BoundSetupContext
import io.github.sndnv.owe.simulation.context.BoundSpawnContext
import io.github.sndnv.owe.simulation.context.BoundUpdateContext
import io.github.sndnv.owe.simulation.log.LogSink
import io.github.sndnv.owe.simulation.SimulationCaches
import io.github.sndnv.owe.simulation.SimulationState
import io.github.sndnv.owe.simulation.map.EffectRegistry
import io.github.sndnv.owe.simulation.map.LayerRegistry
import io.github.sndnv.owe.simulation.map.MapContent
import io.github.sndnv.owe.simulation.map.MapStore
import io.github.sndnv.owe.simulation.map.PlacementConditions
import io.github.sndnv.owe.simulation.map.PlannedPlacements
import io.github.sndnv.owe.simulation.map.Routes
import io.github.sndnv.owe.simulation.map.SpaceTiles
import io.github.sndnv.owe.simulation.movement.MovementRegistry
import io.github.sndnv.owe.simulation.scheduling.ActiveSet
import io.github.sndnv.owe.simulation.scheduling.LongBuffer
import io.github.sndnv.owe.simulation.scheduling.Scheduler
import io.github.sndnv.owe.simulation.store.ColumnStates
import io.github.sndnv.owe.simulation.store.EntityStore
import io.github.sndnv.owe.simulation.store.EntityTypeRegistry

import scala.collection.immutable.SortedMap
import scala.collection.mutable

final class TickRunner(
  registry: EntityTypeRegistry,
  store: EntityStore,
  scheduler: Scheduler,
  space: SpaceId,
  seed: Long,
  partitions: Int,
  systems: Seq[SimulationSystem[?]] = Seq.empty,
  handlers: Seq[EventHandler] = Seq.empty,
  purposes: Seq[RandomPurpose] = Seq.empty,
  sink: LogSink = LogSink.Silent,
  mapStore: Option[MapStore] = None,
  layers: Seq[TileLayer] = Seq.empty,
  areaEffects: Seq[AreaEffect] = Seq.empty,
  placementConditions: Seq[PlacementCondition] = Seq.empty,
  placementHandler: PlacementHandler = PlacementHandler.Free,
  undoSettings: UndoSettings = UndoSettings.Disabled,
  undo: Vector[SimulationState.UndoRecord] = Vector.empty,
  movementLayers: Seq[MovementLayer] = Seq.empty,
  costProfiles: Seq[CostProfile] = Seq.empty,
  transitions: Seq[Transition] = Seq.empty,
  movement: Option[SimulationState.SpaceMovement] = None,
  pathingSettings: PathingSettings = PathingSettings.Disabled
) {
  require(partitions > 0, s"Partitions must be positive but [$partitions] provided")
  requireUniqueNames(kind = "system", names = systems.map(_.name))
  requireUniqueNames(kind = "event handler", names = handlers.map(_.name))

  private val phaseStages: Vector[(Phase, SystemStage, TickStage, TickStage)] = Vector(
    (Phase.Terrain, SystemStage.AfterTerrain, TickStage.TerrainUpdate, TickStage.AfterTerrainSystems),
    (Phase.Buildings, SystemStage.AfterBuildings, TickStage.BuildingsUpdate, TickStage.AfterBuildingsSystems),
    (Phase.Walkers, SystemStage.AfterWalkers, TickStage.WalkersUpdate, TickStage.AfterWalkersSystems)
  )
  private val typesByPhase: Vector[Vector[Int]] =
    Phase.values.toVector.map(phase => registry.types.indices.filter(registry.types(_).phase == phase).toVector)
  private val systemsByStage: Vector[Vector[(SimulationSystem[?], Int)]] =
    SystemStage.values.toVector.map(stage => systems.zipWithIndex.filter(_._1.stage == stage).toVector)
  private val activeByType: Vector[LongBuffer] = registry.types.map(_ => LongBuffer(initialCapacity = 16))
  private val outboxes: Vector[Outbox] = Vector.fill(partitions)(Outbox())
  private val effects: EffectRegistry = EffectRegistry(areaEffects, registry)
  private val layerRegistry: LayerRegistry = LayerRegistry(layers)
  private val movementRegistry: MovementRegistry = MovementRegistry(
    movementLayers = movementLayers,
    costProfiles = costProfiles,
    moduleTransitions = transitions,
    tileLayers = layerRegistry,
    registry = registry
  )
  private val tiles: Option[SpaceTiles] =
    mapStore.map(found =>
      SpaceTiles(
        mapStore = found,
        store = store,
        registry = registry,
        effects = effects,
        movement = movementRegistry,
        space = space,
        seed = seed
      )
    )
  private val conditions: PlacementConditions = PlacementConditions(
    registry = registry,
    layers = layerRegistry,
    placementConditions = placementConditions
  )
  private val updateContexts: Vector[BoundUpdateContext] =
    Vector.fill(partitions)(
      BoundUpdateContext(store = store, spaceTiles = tiles, seed = seed, purposes = purposes, sink = sink)
    )
  private val receiveContext: BoundReceiveContext =
    BoundReceiveContext(store = store, spaceTiles = tiles, seed = seed, purposes = purposes, sink = sink)
  private val receiveOutbox: Outbox = Outbox()
  private val spawnContext: BoundSpawnContext = BoundSpawnContext(store = store, spaceTiles = tiles)
  private val readContext: BoundReadContext =
    BoundReadContext(store = store, viewSpace = space, spaceTiles = tiles, sink = sink)
  private val setupContext: BoundSetupContext = BoundSetupContext(
    store = store,
    scheduler = scheduler,
    contextSpace = space,
    spaceTiles = tiles,
    spawnContext = spawnContext,
    sink = sink
  )
  private val computeContext: BoundComputeContext = BoundComputeContext(
    store = store,
    systemSpace = space,
    spaceTiles = tiles,
    seed = seed,
    purposes = purposes,
    sink = sink
  )
  private val tracing: Tracing = Tracing()
  private val commitContext: BoundCommitContext = BoundCommitContext(
    store = store,
    scheduler = scheduler,
    commitSpace = space,
    spaceTiles = tiles,
    spawnContext = spawnContext,
    sink = sink,
    woken = entity => tracing.woken(entity = entity, reason = TraceEvent.Reason.System)
  )
  private val pending: mutable.ArrayBuffer[Outbox.Envelope] = mutable.ArrayBuffer.empty
  private val events: mutable.ArrayBuffer[Event] = mutable.ArrayBuffer.empty
  private val dying: mutable.ArrayBuffer[EntityId] = mutable.ArrayBuffer.empty
  private val changes: mutable.ArrayBuffer[Outbox.FootprintChange] = mutable.ArrayBuffer.empty
  private var commands: Int = 0
  private var recorded: Vector[SimulationState.UndoRecord] = undo

  def initialize(tick: Tick)(setup: SystemView.Setup => Unit): Unit = {
    setupContext.bind(tick)
    try setup(setupContext)
    finally setupContext.unbind()
    tiles.foreach(_.refreshWalkers().foreach(scheduler.notify))
  }

  def inspect[A](tick: Tick)(read: SystemView => A): A = {
    readContext.bind(tick)
    try read(readContext)
    finally readContext.unbind()
  }

  def validateAction(handler: ActionHandler, action: InputAction, tick: Tick): Option[Rejection] = {
    readContext.bind(tick)
    try handler.validate(readContext, action)
    finally readContext.unbind()
  }

  def applyAction(handler: ActionHandler.Untargeted, action: InputAction, tick: Tick): Unit = {
    commitContext.bind(tick = tick, events = events, depth = 1, deaths = dying)
    try handler.apply(commitContext, action)
    finally commitContext.unbind()
  }

  def check(tick: Tick, candidate: Candidate, planned: PlannedPlacements = PlannedPlacements.Empty): Option[String] = {
    val spaceTiles = requireTiles()
    readContext.bind(tick)
    try conditions.check(tiles = spaceTiles, view = readContext, candidate = candidate, planned = planned)
    finally readContext.unbind()
  }

  def place(
    entityType: EntityType,
    origin: TileCoordinate,
    orientation: Orientation,
    variant: Int,
    faction: FactionId,
    wake: WakeRequest
  )(
    initializer: SpawnContext => Unit
  ): EntityId = {
    val id = placeEntity(
      entityType = entityType,
      origin = origin,
      orientation = orientation,
      variant = variant,
      faction = faction,
      wake = wake
    )(initializer)
    settle()
    id
  }

  def probe(action: CoreAction, player: PlayerId, tick: Tick): ProbeResult =
    action match {
      case CoreAction.Place(name, origin, orientation, slot) =>
        placing(name) { (entityType, placement, _) =>
          slot match {
            case None =>
              planPlacement(
                entityType = entityType,
                placement = placement,
                origins = Vector(origin),
                orientation = orientation,
                area = None,
                player = player,
                tick = tick
              )
            case Some(target) =>
              planSlotted(
                entityType = entityType,
                placement = placement,
                origin = origin,
                orientation = orientation,
                target = target,
                player = player,
                tick = tick
              )
          }
        }
      case CoreAction.PlaceLine(name, from, to, routing) =>
        placing(name) { (entityType, placement, size) =>
          val spaceTiles = requireTiles()
          def holds(tile: TileCoordinate): Boolean = {
            val occupant = spaceTiles.occupant(tile)
            !occupant.isEmpty && (store.typeOf(occupant) eq entityType)
          }
          val route = inspect(tick) { view =>
            Routes.line(from = from, to = to, routing = routing, size = size) { tile =>
              holds(tile) || placement.orientations.exists { allowed =>
                conditions
                  .checkEngine(
                    tiles = spaceTiles,
                    view = view,
                    candidate = Candidate(
                      entityType = entityType,
                      origin = tile,
                      orientation = allowed,
                      variant = 0,
                      faction = FactionId.Empty
                    ),
                    planned = PlannedPlacements.Empty
                  )
                  .isEmpty
              }
            }
          }
          route.fold(ProbeResult.Rejected(Rejection.Engine.NoRoute)) { found =>
            planPlacement(
              entityType = entityType,
              placement = placement,
              origins = found.filterNot(tile => routing == Routing.Pathfind && holds(tile)),
              orientation = None,
              area = None,
              player = player,
              tick = tick
            )
          }
        }
      case CoreAction.PlaceArea(name, area) =>
        placing(name) { (entityType, placement, size) =>
          val origins = for {
            y <- area.origin.y until Math.min(area.origin.y + area.height, size.height)
            x <- area.origin.x until Math.min(area.origin.x + area.width, size.width)
          } yield TileCoordinate(x = x, y = y)
          planPlacement(
            entityType = entityType,
            placement = placement,
            origins = origins.toVector,
            orientation = None,
            area = Some(area),
            player = player,
            tick = tick
          )
        }
      case CoreAction.Demolish(area) =>
        tiles match {
          case None             => ProbeResult.Rejected(Rejection.Engine.NoMap)
          case Some(spaceTiles) => planDemolition(spaceTiles = spaceTiles, area = area, player = player, tick = tick)
        }
      case CoreAction.Undo(sequence) =>
        planUndo(player = player, sequence = sequence, tick = tick)
    }

  def applyCore(action: CoreAction, player: PlayerId, sequence: Long, tick: Tick): Outcome = {
    val result = probe(action = action, player = player, tick = tick)
    result match {
      case ProbeResult.Placing(plan, price, _) =>
        record(
          SimulationState.UndoRecord(
            player = player,
            sequence = sequence,
            tick = tick,
            price = price,
            created = commitPlacement(plan = plan, price = price, tick = tick),
            removed = Vector.empty
          )
        )
      case ProbeResult.Demolishing(plan, price) =>
        record(
          SimulationState.UndoRecord(
            player = player,
            sequence = sequence,
            tick = tick,
            price = price,
            created = Vector.empty,
            removed = commitDemolition(plan = plan, price = price, tick = tick)
          )
        )
      case ProbeResult.Undoing(plan, price) =>
        commitUndo(plan = plan, price = price, tick = tick)
      case ProbeResult.Rejected(_) =>
        ()
    }
    result.outcome
  }

  def records: Vector[SimulationState.UndoRecord] =
    recorded

  def placeStructures(structures: Vector[MapContent.Structure], tick: Tick): Unit = {
    structures.foreach { structure =>
      val entityType = registry.byName.get(structure.entityType) match {
        case Some(found) => found
        case None        => throw IllegalArgumentException(s"Structure type [${structure.entityType}] is not registered")
      }
      val candidate = Candidate(
        entityType = entityType,
        origin = structure.origin,
        orientation = structure.orientation,
        variant = structure.variant,
        faction = structure.faction
      )
      if (conditions.hasCustom) settle()
      checkGroup(tick, candidate).foreach { label =>
        throw IllegalArgumentException(
          s"Structure [${structure.entityType}] at [${structure.origin.x}, ${structure.origin.y}] cannot be placed: [$label]"
        )
      }
      placeGroup(candidate, tick): Unit
    }
    settle()
  }

  def rebuild(tick: Tick): Unit =
    tiles match {
      case Some(spaceTiles) =>
        spaceTiles.rebuild()
        spaceTiles.restoreMovement(state = movement, tick = tick)
      case None =>
        val placed = registry.types.filter(_.placement.isDefined).map(store.count(_, space)).sum
        require(placed == 0, s"Space [${space.value}] has no map but [$placed] placed entities")
        val mobile = registry.types.filter(_.movement.isDefined).map(store.count(_, space)).sum
        require(mobile == 0, s"Space [${space.value}] has no map but [$mobile] mobile entities")
        require(movement.isEmpty, s"Space [${space.value}] has no map but has movement state")
    }

  def caches: Option[SimulationCaches.Space] =
    tiles.map(_.caches)

  def chunkVersion(chunk: Int): Long = requireTiles().mapStore.version(chunk)

  def footprintOf(entity: EntityId): Vector[TileCoordinate] = requireTiles().footprintOf(entity)

  def movementState: Option[SimulationState.SpaceMovement] =
    tiles.flatMap(_.movementState)

  private def requireTiles(): SpaceTiles =
    tiles match {
      case Some(found) => found
      case None        => throw IllegalStateException(s"Space [${space.value}] has no map")
    }

  private def placing(name: String)(plan: (EntityType, Placement, MapSize) => ProbeResult): ProbeResult =
    registry.byName.get(name) match {
      case None             => ProbeResult.Rejected(Rejection.Engine.UnknownEntityType)
      case Some(entityType) =>
        (entityType.placement, tiles) match {
          case (None, _)                           => ProbeResult.Rejected(Rejection.Engine.NotPlaceable)
          case (_, None)                           => ProbeResult.Rejected(Rejection.Engine.NoMap)
          case (Some(placement), Some(spaceTiles)) => plan(entityType, placement, spaceTiles.mapStore.size)
        }
    }

  private def planPlacement(
    entityType: EntityType,
    placement: Placement,
    origins: Vector[TileCoordinate],
    orientation: Option[Orientation],
    area: Option[TileRectangle],
    player: PlayerId,
    tick: Tick
  ): ProbeResult =
    if (orientation.exists(!placement.orientations.contains(_))) ProbeResult.Rejected(Rejection.Engine.OrientationNotAllowed)
    else {
      var planned = PlannedPlacements.Empty
      val chosen = Vector.newBuilder[Candidate]
      val skipped = Vector.newBuilder[(TileCoordinate, String)]
      var considered = 0
      origins.foreach { origin =>
        val viable = orientation
          .fold(placement.orientations)(Vector(_))
          .map(allowed =>
            Candidate(
              entityType = entityType,
              origin = origin,
              orientation = allowed,
              variant = 0,
              faction = FactionId.Empty
            )
          )
          .filter { candidate =>
            val positions = groupOf(candidate).flatMap(PlannedPlacements.positionsOf)
            !positions.exists(planned.contains) && area.forall(rectangle => positions.forall(inside(rectangle, _)))
          }
        if (viable.nonEmpty) {
          considered += 1
          firstPassing(tick = tick, candidates = viable, planned = planned) match {
            case Right(candidate) =>
              chosen += candidate
              planned = groupOf(candidate).foldLeft(planned)(_.added(_))
            case Left(label) =>
              skipped += (origin -> label)
          }
        }
      }
      val placements = chosen.result()
      val failures = skipped.result()
      if (considered == 0) ProbeResult.Rejected(Rejection.Engine.NothingToPlace)
      else if (placements.isEmpty || (failures.nonEmpty && placement.partial == Placement.Partial.Reject))
        ProbeResult.Rejected(Rejection.Engine.PlacementBlocked(failures.head._2))
      else
        priced(
          plan = PlacementPlan(
            player = player,
            entityType = entityType,
            placements = placements,
            skipped = failures.map(_._1)
          ),
          failures = failures,
          tick = tick
        )
    }

  private def planSlotted(
    entityType: EntityType,
    placement: Placement,
    origin: TileCoordinate,
    orientation: Option[Orientation],
    target: CoreAction.Slot,
    player: PlayerId,
    tick: Tick
  ): ProbeResult = {
    val spaceTiles = requireTiles()
    val parent = target.parent
    val matched = Option
      .when(store.isAlive(parent) && store.spaceOf(parent) == space && store.typeOf(parent).placement.isDefined)(
        spaceTiles.placementOf(parent)
      )
      .flatMap { placed =>
        spaceTiles
          .slotsOf(parent)
          .lift(target.index)
          .filter(slot => placed.origin.x + slot.offset.dx == origin.x && placed.origin.y + slot.offset.dy == origin.y)
          .map(slot => (placed, slot))
      }
    matched match {
      case None                                                          => ProbeResult.Rejected(Rejection.Engine.UnknownSlot)
      case Some((_, slot)) if !slot.types.contains(entityType.name)      => ProbeResult.Rejected(Rejection.Engine.SlotNotAllowed)
      case Some(_) if spaceTiles.childAt(parent, target.index).isDefined => ProbeResult.Rejected(Rejection.Engine.SlotTaken)
      case Some(_) if orientation.exists(!placement.orientations.contains(_)) =>
        ProbeResult.Rejected(Rejection.Engine.OrientationNotAllowed)
      case Some((placed, _)) =>
        val preferred = orientationFor(entityType, placed.orientation)
        val candidates = orientation
          .fold(preferred +: placement.orientations.filterNot(_ == preferred))(Vector(_))
          .map { chosen =>
            Candidate(
              entityType = entityType,
              origin = origin,
              orientation = chosen,
              variant = 0,
              faction = placed.faction,
              attachment = Some(Candidate.Attachment(parent, target.index))
            )
          }
        firstPassing(tick = tick, candidates = candidates, planned = PlannedPlacements.Empty) match {
          case Left(label)      => ProbeResult.Rejected(Rejection.Engine.PlacementBlocked(label))
          case Right(candidate) =>
            priced(
              plan = PlacementPlan(
                player = player,
                entityType = entityType,
                placements = Vector(candidate),
                skipped = Vector.empty
              ),
              failures = Vector.empty,
              tick = tick
            )
        }
    }
  }

  private def priced(plan: PlacementPlan, failures: Vector[(TileCoordinate, String)], tick: Tick): ProbeResult =
    verdict(tick)(placementHandler.validate(_, plan)) match {
      case PlacementHandler.Verdict.Rejected(rejection) => ProbeResult.Rejected(rejection)
      case PlacementHandler.Verdict.Approved(price)     =>
        ProbeResult.Placing(plan = plan, price = price, reasons = SortedMap.from(failures))
    }

  private def commitPlacement(plan: PlacementPlan, price: Long, tick: Tick): Vector[EntityId] = {
    val groups = plan.placements.map(placeGroup(_, tick))
    settle()
    commit(tick)(context => placementHandler.apply(context = context, plan = plan, price = price, placed = groups.map(_.head)))
    groups.flatten
  }

  private def placeGroup(candidate: Candidate, tick: Tick): Vector[EntityId] = {
    val id = placeCandidate(candidate, tick)
    id +: atomicChildren(candidate, id).toVector.flatten.map(placeCandidate(_, tick))
  }

  private def placeEntity(
    entityType: EntityType,
    origin: TileCoordinate,
    orientation: Orientation,
    variant: Int,
    faction: FactionId,
    wake: WakeRequest
  )(
    initializer: SpawnContext => Unit
  ): EntityId = {
    val id = requireTiles().place(
      entityType = entityType,
      origin = origin,
      orientation = orientation,
      variant = variant,
      faction = faction
    )
    spawnContext.bind(id)
    try initializer(spawnContext)
    finally spawnContext.unbind()
    scheduler.request(id, wake)
    id
  }

  private def placeCandidate(candidate: Candidate, tick: Tick): EntityId = {
    val id = placeEntity(
      entityType = candidate.entityType,
      origin = candidate.origin,
      orientation = candidate.orientation,
      variant = candidate.variant,
      faction = candidate.faction,
      wake = WakeRequest.at(tick)
    ) {
      placementHandler.initialize(_, candidate)
    }
    candidate.attachment.foreach(attachment =>
      requireTiles().link(child = id, parent = attachment.parent, slot = attachment.slot)
    )
    id
  }

  private def checkGroup(
    tick: Tick,
    candidate: Candidate,
    planned: PlannedPlacements = PlannedPlacements.Empty
  ): Option[String] =
    check(tick = tick, candidate = candidate, planned = planned).orElse {
      atomicChildren(candidate, EntityId.Empty) match {
        case None           => Some(TickRunner.OffMap)
        case Some(children) =>
          sequentially(children, planned.added(candidate))((child, overlay) =>
            check(tick = tick, candidate = child, planned = overlay)
          )
      }
    }

  private def firstPassing(tick: Tick, candidates: Vector[Candidate], planned: PlannedPlacements): Either[String, Candidate] =
    checkGroup(tick = tick, candidate = candidates.head, planned = planned) match {
      case None        => Right(candidates.head)
      case Some(label) =>
        candidates.tail
          .find(candidate => checkGroup(tick = tick, candidate = candidate, planned = planned).isEmpty)
          .toRight(label)
    }

  private def sequentially(candidates: Vector[Candidate], planned: PlannedPlacements)(
    check: (Candidate, PlannedPlacements) => Option[String]
  ): Option[String] =
    candidates.headOption.flatMap { candidate =>
      check(candidate, planned).orElse(sequentially(candidates.tail, planned.added(candidate))(check))
    }

  private def groupOf(candidate: Candidate): Vector[Candidate] =
    candidate +: atomicChildren(candidate, EntityId.Empty).toVector.flatten

  private def atomicChildren(candidate: Candidate, parent: EntityId): Option[Vector[Candidate]] =
    candidate.entityType.placement.filter(_.assembly == Placement.Assembly.Atomic) match {
      case None            => Some(Vector.empty)
      case Some(placement) =>
        val size = requireTiles().mapStore.size
        val slots = placement.oriented(candidate.variant, candidate.orientation).slots
        val origins = slots.map(slot => (candidate.origin.x + slot.offset.dx, candidate.origin.y + slot.offset.dy))
        Option.when(origins.forall((x, y) => x >= 0 && y >= 0 && x < size.width && y < size.height)) {
          slots.lazyZip(origins).lazyZip(slots.indices).map { (slot, position, index) =>
            val childType = registry.byName(slot.types.head)
            Candidate(
              entityType = childType,
              origin = TileCoordinate(x = position._1, y = position._2),
              orientation = orientationFor(childType, candidate.orientation),
              variant = 0,
              faction = candidate.faction,
              attachment = Some(Candidate.Attachment(parent, index))
            )
          }
        }
    }

  private def orientationFor(entityType: EntityType, preferred: Orientation): Orientation = {
    val allowed = entityType.placement.toVector.flatMap(_.orientations)
    if (allowed.contains(preferred)) preferred else allowed.head
  }

  private def inside(area: TileRectangle, position: (Int, Int)): Boolean =
    position._1 >= area.origin.x && position._1 < area.origin.x + area.width &&
      position._2 >= area.origin.y && position._2 < area.origin.y + area.height

  private def planDemolition(spaceTiles: SpaceTiles, area: TileRectangle, player: PlayerId, tick: Tick): ProbeResult = {
    val covered = mutable.TreeSet.empty[EntityId]
    registry.types.filter(_.placement.isDefined).foreach(entityType => spaceTiles.foreach(entityType, area)(covered += _))
    val found = cascaded(spaceTiles = spaceTiles, roots = covered.toVector, kept = Vector.empty)
    if (found.isEmpty) ProbeResult.Rejected(Rejection.Engine.NothingToDemolish)
    else if (
      found.exists(id => demolishes(id, Placement.Demolition.Forbid) && spaceTiles.childrenOf(id).exists(!found.contains(_)))
    ) ProbeResult.Rejected(Rejection.Engine.HasChildren)
    else {
      val plan = DemolitionPlan(player = player, area = area, entities = found.toVector)
      verdict(tick)(placementHandler.validate(_, plan)) match {
        case PlacementHandler.Verdict.Rejected(rejection) => ProbeResult.Rejected(rejection)
        case PlacementHandler.Verdict.Approved(price)     => ProbeResult.Demolishing(plan, price)
      }
    }
  }

  private def commitDemolition(plan: DemolitionPlan, price: Long, tick: Tick): Vector[EntityTypeState] = {
    val removed = registry.types.indices.toVector.flatMap { typeIndex =>
      val entities = plan.entities.filter(store.typeIndexOf(_) == typeIndex)
      Option.when(entities.nonEmpty)(
        ColumnStates.capture(store = store, entityType = registry.types(typeIndex), entities = entities)
      )
    }
    val spaceTiles = requireTiles()
    val orphans = survivingChildren(spaceTiles, plan.entities)
    commit(tick)(context => placementHandler.apply(context = context, plan = plan, price = price))
    demolish(plan.entities)
    orphans.foreach(spaceTiles.unlink)
    settle()
    removed
  }

  private def demolishes(id: EntityId, policy: Placement.Demolition): Boolean =
    store.typeOf(id).placement.map(_.demolition).contains(policy)

  private def cascaded(spaceTiles: SpaceTiles, roots: Vector[EntityId], kept: Vector[EntityId]): mutable.TreeSet[EntityId] = {
    val found = mutable.TreeSet.from(roots)
    var frontier = found.toVector
    while (frontier.nonEmpty) {
      val added = frontier
        .filter(demolishes(_, Placement.Demolition.Cascade))
        .flatMap(spaceTiles.childrenOf)
        .filterNot(id => found.contains(id) || kept.contains(id))
      found ++= added
      frontier = added
    }
    found
  }

  private def survivingChildren(spaceTiles: SpaceTiles, removed: Vector[EntityId]): Vector[EntityId] = {
    val removing = mutable.TreeSet.from(removed)
    removed.flatMap(spaceTiles.childrenOf).filterNot(removing.contains)
  }

  private def planUndo(player: PlayerId, sequence: Long, tick: Tick): ProbeResult = {
    val position = recordOf(player, sequence)
    Option.when(position >= 0)(recorded(position)) match {
      case None                                                => ProbeResult.Rejected(Rejection.Engine.NothingToUndo)
      case Some(entry) if !entry.created.forall(store.isAlive) => ProbeResult.Rejected(Rejection.Engine.UndoTargetChanged)
      case Some(entry) if entry.created.exists(requireTiles().childrenOf(_).exists(!entry.created.contains(_))) =>
        ProbeResult.Rejected(Rejection.Engine.UndoTargetChanged)
      case Some(entry) =>
        val restoring = entry.removed.flatMap(ColumnStates.candidates(registry, _))
        sequentially(restoring, PlannedPlacements.Empty)((candidate, overlay) =>
          checkEngine(tick = tick, candidate = candidate, planned = overlay)
        ) match {
          case Some(label) => ProbeResult.Rejected(Rejection.Engine.PlacementBlocked(label))
          case None        =>
            val plan = UndoPlan(
              player = player,
              sequence = sequence,
              tick = entry.tick,
              price = entry.price,
              removing = entry.created,
              restoring = restoring
            )
            verdict(tick)(placementHandler.validate(_, plan)) match {
              case PlacementHandler.Verdict.Rejected(rejection) => ProbeResult.Rejected(rejection)
              case PlacementHandler.Verdict.Approved(price)     => ProbeResult.Undoing(plan, price)
            }
        }
    }
  }

  private def recordOf(player: PlayerId, sequence: Long): Int =
    recorded.lastIndexWhere(entry => entry.player == player && entry.sequence == sequence)

  private def commitUndo(plan: UndoPlan, price: Long, tick: Tick): Unit = {
    val position = recordOf(plan.player, plan.sequence)
    val restored = recorded(position).removed.flatMap { state =>
      val entityType = registry.byName(state.name)
      val entities = ColumnStates.candidates(registry, state).map { candidate =>
        placeEntity(
          entityType = entityType,
          origin = candidate.origin,
          orientation = candidate.orientation,
          variant = candidate.variant,
          faction = candidate.faction,
          wake = WakeRequest.at(tick)
        )(_ => ())
      }
      ColumnStates.write(store = store, entityType = entityType, state = state, entities = entities)
      state.entities.zip(entities)
    }
    val spaceTiles = requireTiles()
    val renamed = SortedMap.from(restored)
    restored.foreach { (_, id) =>
      val placed = spaceTiles.placementOf(id)
      val parent = renamed.getOrElse(placed.parent, placed.parent)
      if (
        store.isAlive(parent) && spaceTiles.childAt(parent, placed.slot).isEmpty &&
        spaceTiles.fitsSlot(child = id, parent = parent, slot = placed.slot)
      ) spaceTiles.link(child = id, parent = parent, slot = placed.slot)
      else spaceTiles.link(child = id, parent = EntityId.Empty, slot = 0)
    }
    recorded = recorded.patch(position, Vector.empty, 1)
    settle()
    commit(tick)(context => placementHandler.apply(context = context, plan = plan, price = price, restored = restored.map(_._2)))
    demolish(plan.removing)
    settle()
  }

  private def checkEngine(tick: Tick, candidate: Candidate, planned: PlannedPlacements): Option[String] =
    inspect(tick)(view => conditions.checkEngine(tiles = requireTiles(), view = view, candidate = candidate, planned = planned))

  private def demolish(entities: Vector[EntityId]): Unit = {
    val spaceTiles = requireTiles()
    entities.foreach { id =>
      scheduler.cancel(id)
      spaceTiles.remove(id)
      store.despawn(id)
      tracing.despawned(id)
    }
  }

  private def record(entry: SimulationState.UndoRecord): Unit =
    if (undoSettings.depth > 0) {
      val kept =
        if (recorded.count(_.player == entry.player) < undoSettings.depth) recorded
        else recorded.patch(recorded.indexWhere(_.player == entry.player), Vector.empty, 1)
      recorded = kept :+ entry
    }

  private def verdict(tick: Tick)(decide: SystemView => PlacementHandler.Verdict): PlacementHandler.Verdict = {
    readContext.bind(tick)
    try decide(readContext)
    finally readContext.unbind()
  }

  private def commit(tick: Tick)(body: SystemView.Commit => Unit): Unit = {
    commitContext.bind(tick = tick, events = events, depth = 1, deaths = dying)
    try body(commitContext)
    finally commitContext.unbind()
  }

  def enqueueCommand(target: EntityId, command: Command): Unit = {
    pending += Outbox.Envelope(target = target, source = EntityId.Empty, sequence = commands, message = command)
    commands += 1
  }

  def trace(tick: Tick, observer: TickObserver): Unit =
    tracing.begin(tick = tick, observer = observer)

  def run(tick: Tick, observer: TickObserver = TickObserver.Silent): Unit = {
    trace(tick = tick, observer = observer)
    observe(observer, TickStage.Activation)(groupByType(scheduler.activate(tick)))
    observe(observer, TickStage.StartSystems)(runSystems(SystemStage.Start, tick))
    phaseStages.foreach { (phase, systemStage, updateStage, systemsStage) =>
      if (phase == Phase.Walkers) observe(observer, TickStage.Motion) {
        settle()
        advance(tick)
      }
      observe(observer, updateStage) {
        val updated = update(phase, tick)
        merge(tick)
        updated
      }
      observe(observer, systemsStage)(runSystems(systemStage, tick))
    }
    observe(observer, TickStage.Delivery) {
      val delivered = deliver(tick)
      applyDeaths()
      delivered
    }
    observe(observer, TickStage.Pathing)(servePaths())
    observe(observer, TickStage.EndSystems)(runSystems(SystemStage.End, tick))
    observe(observer, TickStage.Events) {
      val handled = flushEvents(tick)
      applyDeaths()
      handled
    }
    recorded = recorded.filter(entry => tick.value - entry.tick.value < undoSettings.window)
    trace(tick = tick, observer = TickObserver.Silent)
  }

  private def observe(observer: TickObserver, stage: TickStage)(body: => Int): Unit = {
    observer.started(space, stage)
    observer.finished(space = space, stage = stage, count = body)
  }

  private def groupByType(active: ActiveSet): Int = {
    activeByType.foreach(_.clear())
    (0 until active.size).foreach { position =>
      val id = active(position)
      activeByType(store.typeIndexOf(id)).add(id.value)
    }
    active.size
  }

  private def update(phase: Phase, tick: Tick): Int = {
    typesByPhase(phase.ordinal).foreach { typeIndex =>
      val entityType = registry.types(typeIndex)
      val ids = activeByType(typeIndex)
      (0 until partitions).foreach { partition =>
        val start = ((partition.toLong * ids.size) / partitions).toInt
        val end = (((partition + 1).toLong * ids.size) / partitions).toInt
        val context = updateContexts(partition)
        val outbox = outboxes(partition)
        (start until end).foreach { position =>
          val id = EntityId.fromValue(ids(position))
          context.bind(self = id, tick = tick, space = space, phase = phase, outbox = outbox)
          val wake =
            try entityType.update(context)
            finally context.unbind()
          outbox.addWake(id, wake)
        }
      }
    }
    typesByPhase(phase.ordinal).map(activeByType(_).size).sum
  }

  private def merge(tick: Tick): Unit = {
    outboxes.flatMap(_.spawns).sortBy(request => (request.source, request.sequence)).foreach { request =>
      val id = store.spawn(request.entityType, space)
      spawnContext.initialize(id)(request.initializer)
      scheduler.request(id, request.wake)
      tracing.spawned(source = request.source, spawned = id, typeName = request.entityType.name)
    }
    outboxes.flatMap(_.movements).sortBy(request => (request.walker, request.sequence)).foreach {
      case Outbox.MovementRequest.Route(walker, _, goal, priority, shared) =>
        requireTiles().route(walker = walker, goal = goal, priority = priority, shared = shared, tick = tick)
        tracing.queued(walker)(goal.toString)
      case Outbox.MovementRequest.Roam(walker, _, roaming, home, priority) =>
        if (requireTiles().roam(walker = walker, roaming = roaming, home = home, priority = priority, tick = tick)) {
          scheduler.notify(walker)
          tracing.woken(entity = walker, reason = TraceEvent.Reason.Failed)
        }
    }
    outboxes.flatMap(_.hubs).sortBy(change => (change.hub.entity, change.sequence)).foreach { change =>
      if (change.declared) requireTiles().declareHub(change.hub) else requireTiles().removeHub(change.hub)
    }
    events ++= outboxes.flatMap(_.events).sortBy(record => (record.source, record.sequence)).map(_.event)
    outboxes.flatMap(_.stamps).sortBy(stamp => (stamp.walker, stamp.sequence)).foreach(_.write())
    outboxes.foreach { outbox =>
      (0 until outbox.wakeIds.size).foreach { position =>
        val id = EntityId.fromValue(outbox.wakeIds(position))
        val wake = WakeRequest.fromValue(outbox.wakeRequests(position))
        scheduler.request(id, wake)
        tracing.requested(entity = id, wake = wake)
      }
      pending ++= outbox.messages
      dying ++= outbox.despawns
      changes ++= outbox.changes
      outbox.clear()
    }
    tracing.flushTimers()
  }

  private def applyChanges(tick: Tick): Unit = {
    val changed = mutable.TreeSet.empty[EntityId]
    changes.sortInPlaceBy(change => (change.initiator, change.sequence))
    changes.foreach { change =>
      val involved = change.initiator +: change.absorbed
      if (!involved.exists(changed.contains)) {
        val parts = change.parts.map(part => (part.origin, part.variant))
        val spaceTiles = requireTiles()
        spaceTiles
          .reshape(initiator = change.initiator, variant = change.variant, absorbed = change.absorbed, parts = parts)
          .foreach { created =>
            changed ++= involved
            spaceTiles
              .childrenOf(change.initiator)
              .filterNot(child =>
                spaceTiles.fitsSlot(child = child, parent = change.initiator, slot = spaceTiles.placementOf(child).slot)
              )
              .foreach(spaceTiles.unlink)
            settle()
            change.parts.zip(created).foreach { (part, id) =>
              scheduler.request(id, part.wake)
              initialize(tick, id)(part.initializer)
            }
            initialize(tick, change.initiator)(change.initializer)
            val children =
              cascaded(spaceTiles = spaceTiles, roots = change.absorbed, kept = involved).toVector
                .filterNot(change.absorbed.contains)
            val orphans = survivingChildren(spaceTiles, change.absorbed ++ children)
            change.absorbed.foreach { id =>
              scheduler.cancel(id)
              store.despawn(id)
              tracing.despawned(id)
            }
            demolish(children)
            orphans.foreach(spaceTiles.unlink)
            settle()
            changed ++= children
          }
      }
    }
    changes.clear()
  }

  private def initialize(tick: Tick, id: EntityId)(initializer: (SystemView, SpawnContext) => Unit): Unit = {
    readContext.bind(tick)
    spawnContext.bind(id)
    try initializer(readContext, spawnContext)
    finally {
      spawnContext.unbind()
      readContext.unbind()
    }
  }

  private def deliver(tick: Tick): Int = {
    tiles.foreach(_.claim().foreach { id =>
      scheduler.notify(id)
      tracing.woken(entity = id, reason = TraceEvent.Reason.Blocked)
    })
    applyChanges(tick)
    pending.sortInPlace()
    var delivered = 0
    var position = 0
    while (position < pending.size) {
      val target = pending(position).target
      var end = position
      while (end < pending.size && pending(end).target == target) end += 1
      (position until end).foreach(index => tracing.sent(pending(index)))
      if (store.isAlive(target)) {
        val entityType = store.typeOf(target)
        receiveContext.bind(self = target, tick = tick, space = space, outbox = receiveOutbox)
        try
          (position until end).foreach { index =>
            tracing.received(pending(index))
            entityType.receive(context = receiveContext, source = pending(index).source, message = pending(index).message)
          }
        finally receiveContext.unbind()
        scheduler.notify(target)
        val sources = position until end
        tracing.delivered(target)(sources.map(pending(_).source))
        delivered += end - position
      }
      position = end
    }
    pending.clear()
    commands = 0
    events ++= receiveOutbox.events.sortBy(record => (record.source, record.sequence)).map(_.event)
    dying ++= receiveOutbox.despawns
    receiveOutbox.clear()
    delivered
  }

  private def runSystems(stage: SystemStage, tick: Tick): Int = {
    val due = systemsByStage(stage.ordinal).filter(_._1.isDue(tick))
    due.foreach((system, index) => runSystem(system = system, index = index, tick = tick))
    due.size
  }

  private def runSystem[R](system: SimulationSystem[R], index: Int, tick: Tick): Unit = {
    computeContext.bind(tick, index)
    val result =
      try system.compute(computeContext)
      finally computeContext.unbind()
    commitContext.bind(tick = tick, events = events, depth = 1, deaths = dying)
    try system.commit(commitContext, result)
    finally commitContext.unbind()
  }

  private def flushEvents(tick: Tick): Int = {
    var current = events.toVector
    var depth = 1
    var handled = 0
    events.clear()
    while (current.nonEmpty) {
      val emitted = mutable.ArrayBuffer.empty[Event]
      current.foreach { event =>
        handlers.foreach { handler =>
          commitContext.bind(tick = tick, events = emitted, depth = depth + 1, deaths = dying)
          try handler.handle(commitContext, event)
          finally commitContext.unbind()
        }
      }
      handled += current.size
      current = emitted.toVector
      depth += 1
    }
    handled
  }

  private def applyDeaths(): Unit = {
    val ids = dying.sorted.distinct.filter(store.isAlive).toVector
    dying.clear()
    val removed = tiles
      .fold(ids)(spaceTiles =>
        cascaded(spaceTiles = spaceTiles, roots = ids.filter(isPlaced), kept = Vector.empty).toVector ++ ids
      )
      .distinct
      .sorted
    val orphans = tiles.fold(Vector.empty[EntityId])(survivingChildren(_, removed.filter(isPlaced)))
    removed.foreach { id =>
      scheduler.cancel(id)
      if (isPlaced(id)) tiles.foreach(_.remove(id))
      tiles.foreach(_.removeWalker(id))
      store.despawn(id)
      tracing.despawned(id)
    }
    tiles.foreach(spaceTiles => orphans.foreach(spaceTiles.unlink))
    settle()
  }

  private def advance(tick: Tick): Int =
    tiles.fold(0) { spaceTiles =>
      val (moved, woken) = spaceTiles.advance(tick)
      spaceTiles.replanned.foreach(walker => tracing.queued(walker)(TickRunner.Replan))
      woken.foreach(walker => tracing.moved(walker)(spaceTiles.statusOf(walker)))
      typesByPhase(Phase.Walkers.ordinal).foreach { typeIndex =>
        val ids = activeByType(typeIndex)
        val updated = (0 until ids.size).map(position => EntityId.fromValue(ids(position))) ++
          woken.filter(store.typeIndexOf(_) == typeIndex)
        ids.clear()
        updated.distinct.sorted.foreach(id => ids.add(id.value))
      }
      moved
    }

  private def servePaths(): Int =
    tiles.fold(0) { spaceTiles =>
      val served = spaceTiles.servePaths(pathingSettings.budget)
      served.foreach { walker =>
        scheduler.notify(walker)
        tracing.served(walker)(spaceTiles.statusOf(walker))
      }
      served.size
    }

  private def settle(): Unit =
    tiles.foreach { spaceTiles =>
      spaceTiles.refreshNetworks().foreach { id =>
        scheduler.notify(id)
        tracing.woken(entity = id, reason = TraceEvent.Reason.NetworkChanged)
      }
      spaceTiles.refreshWalkers().foreach { walker =>
        scheduler.notify(walker)
        tracing.woken(entity = walker, reason = TraceEvent.Reason.RoadLost)
      }
    }

  private def isPlaced(id: EntityId): Boolean =
    store.typeOf(id).placement.isDefined

  private def requireUniqueNames(kind: String, names: Seq[String]): Unit = {
    require(names.forall(_.nonEmpty), s"The names of all [$kind] entries must not be empty")
    require(names.diff(names.distinct).isEmpty, s"Duplicate [$kind] names found: [${names.diff(names.distinct).mkString(", ")}]")
  }
}

object TickRunner {
  private val OffMap: String = Condition.InBounds().label

  private val Replan: String = "replan"
}
