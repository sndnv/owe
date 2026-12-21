package io.github.sndnv.owe.simulation

import io.github.sndnv.owe.api.core.FactionId
import io.github.sndnv.owe.api.core.SpaceId
import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.entity.EntityType
import io.github.sndnv.owe.api.entity.SpawnContext
import io.github.sndnv.owe.api.entity.WakeRequest
import io.github.sndnv.owe.api.input.ActionHandler
import io.github.sndnv.owe.api.input.Command
import io.github.sndnv.owe.api.input.CoreAction
import io.github.sndnv.owe.api.input.InputAction
import io.github.sndnv.owe.api.input.InputResult
import io.github.sndnv.owe.api.input.Outcome
import io.github.sndnv.owe.api.input.Payload
import io.github.sndnv.owe.api.input.PlayerId
import io.github.sndnv.owe.api.input.Rejection
import io.github.sndnv.owe.api.map.Orientation
import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.api.module.EngineApi
import io.github.sndnv.owe.api.module.GameModule
import io.github.sndnv.owe.api.placement.ProbeResult
import io.github.sndnv.owe.api.system.SystemView
import io.github.sndnv.owe.simulation.map.LayerRegistry
import io.github.sndnv.owe.simulation.map.MapContent
import io.github.sndnv.owe.simulation.map.MapStore
import io.github.sndnv.owe.simulation.scheduling.Scheduler
import io.github.sndnv.owe.simulation.store.ColumnStates
import io.github.sndnv.owe.simulation.store.EntityStore
import io.github.sndnv.owe.simulation.store.EntityTypeRegistry
import io.github.sndnv.owe.simulation.tick.TickObserver
import io.github.sndnv.owe.simulation.tick.TickRunner

import scala.collection.immutable.SortedMap
import scala.collection.immutable.SortedSet
import scala.collection.mutable

final class Simulation private (
  val module: GameModule,
  seed: Long,
  registry: EntityTypeRegistry,
  store: EntityStore,
  schedulers: SortedMap[SpaceId, Scheduler],
  maps: SortedMap[SpaceId, MapStore],
  undo: SortedMap[SpaceId, Vector[SimulationState.UndoRecord]],
  movement: SortedMap[SpaceId, SimulationState.SpaceMovement],
  settings: SimulationSettings,
  start: Tick
) {
  private val runners: SortedMap[SpaceId, TickRunner] = schedulers.map { (space, scheduler) =>
    space -> TickRunner(
      registry = registry,
      store = store,
      scheduler = scheduler,
      space = space,
      seed = seed,
      partitions = settings.partitions,
      systems = module.systems,
      handlers = module.eventHandlers,
      purposes = module.randomPurposes,
      sink = settings.logSink,
      mapStore = maps.get(space),
      layers = module.tileLayers,
      areaEffects = module.areaEffects,
      placementConditions = module.placementConditions,
      placementHandler = module.placementHandler,
      undoSettings = module.undoSettings,
      undo = undo.getOrElse(space, Vector.empty),
      movementLayers = module.movementLayers,
      costProfiles = module.costProfiles,
      transitions = module.transitions,
      movement = movement.get(space),
      pathingSettings = module.pathingSettings
    )
  }
  private val handlers: SortedMap[String, ActionHandler] =
    SortedMap.from(module.actionHandlers.map(handler => handler.kind.name -> handler))
  private val received: mutable.TreeSet[(PlayerId, Long)] = mutable.TreeSet.empty
  private var current: Long = start.value
  private var submitted: Boolean = false

  def tick: Tick = Tick(current)

  def submit(inputs: Seq[InputAction], observer: TickObserver = TickObserver.Silent): Seq[InputResult] = {
    inputs.foreach { action =>
      require(action.tick == tick, s"Input for tick [${action.tick.value}] submitted during tick [$current]")
    }
    submitted = true
    runners.values.foreach(_.trace(tick = tick, observer = observer))
    inputs.sortBy(action => (action.player, action.sequence)).map { action =>
      val result =
        if (received.add((action.player, action.sequence))) outcome(action)
        else Outcome.Rejected(Rejection.Engine.DuplicateInput)
      InputResult(player = action.player, sequence = action.sequence, outcome = result)
    }
  }

  def step(observer: TickObserver = TickObserver.Silent): Unit = {
    runners.values.foreach(_.run(tick, observer))
    current += 1L
    submitted = false
    received.clear()
  }

  def spaces: Vector[SpaceId] = runners.keys.toVector

  def inspect[A](space: SpaceId)(read: SystemView => A): A = {
    require(runners.contains(space), s"Space [${space.value}] does not exist")
    runners(space).inspect(tick)(read)
  }

  def chunkVersion(space: SpaceId, chunk: Int): Long = {
    require(runners.contains(space), s"Space [${space.value}] does not exist")
    runners(space).chunkVersion(chunk)
  }

  def footprintOf(space: SpaceId, entity: EntityId): Vector[TileCoordinate] = {
    require(runners.contains(space), s"Space [${space.value}] does not exist")
    runners(space).footprintOf(entity)
  }

  def spaceOf(entity: EntityId): Option[SpaceId] =
    Option.when(store.isAlive(entity))(store.spaceOf(entity))

  def probe(space: SpaceId, player: PlayerId, action: CoreAction): ProbeResult =
    runners.get(space) match {
      case None         => ProbeResult.Rejected(Rejection.Engine.UnknownSpace)
      case Some(runner) => runner.probe(action = action, player = player, tick = tick)
    }

  private[owe] def place(
    space: SpaceId,
    entityType: EntityType,
    origin: TileCoordinate,
    orientation: Orientation,
    variant: Int,
    faction: FactionId,
    wake: WakeRequest
  )(initializer: SpawnContext => Unit): EntityId = {
    require(runners.contains(space), s"Space [${space.value}] does not exist")
    runners(space).place(
      entityType = entityType,
      origin = origin,
      orientation = orientation,
      variant = variant,
      faction = faction,
      wake = wake
    )(initializer)
  }

  def caches(): SimulationCaches =
    SimulationCaches(runners.values.toVector.flatMap(_.caches))

  def snapshot(): SimulationState = {
    require(!submitted, s"A snapshot cannot be taken between submitting inputs and stepping tick [$current]")
    val alive = store.alive
    SimulationState(
      tick = tick,
      seed = seed,
      allocator = store.allocatorState,
      spaces = schedulers.toVector.map { (space, scheduler) =>
        SimulationState.Space(
          space = space,
          entities = alive.filter(store.spaceOf(_) == space),
          wakes = scheduler.wakes,
          notified = scheduler.notifications,
          map = maps.get(space).map(_.state),
          undo = runners(space).records,
          movement = runners(space).movementState
        )
      },
      entityTypes = registry.types.zipWithIndex.map { (entityType, typeIndex) =>
        ColumnStates.capture(store = store, entityType = entityType, entities = alive.filter(store.typeIndexOf(_) == typeIndex))
      }
    )
  }

  private def outcome(action: InputAction): Outcome =
    action.payload match {
      case Payload.Core(coreAction) =>
        runners.get(action.space) match {
          case None         => Outcome.Rejected(Rejection.Engine.UnknownSpace)
          case Some(runner) =>
            runner.applyCore(action = coreAction, player = action.player, sequence = action.sequence, tick = tick)
        }
      case Payload.Module(kind, target, _) =>
        (runners.get(action.space), handlers.get(kind.name)) match {
          case (None, _)                     => Outcome.Rejected(Rejection.Engine.UnknownSpace)
          case (_, None)                     => Outcome.Rejected(Rejection.Engine.UnknownAction)
          case (Some(runner), Some(handler)) =>
            (handler, target) match {
              case (_: ActionHandler.Targeted, None)           => Outcome.Rejected(Rejection.Engine.TargetRequired)
              case (_: ActionHandler.Untargeted, Some(_))      => Outcome.Rejected(Rejection.Engine.TargetNotAllowed)
              case (_, Some(entity)) if !store.isAlive(entity) => Outcome.Rejected(Rejection.Engine.TargetNotAlive)
              case (_, Some(entity)) if store.spaceOf(entity) != action.space =>
                Outcome.Rejected(Rejection.Engine.TargetInOtherSpace)
              case _ =>
                runner.validateAction(handler = handler, action = action, tick = tick) match {
                  case Some(rejection) => Outcome.Rejected(rejection)
                  case None            =>
                    (handler, target) match {
                      case (untargeted: ActionHandler.Untargeted, _) =>
                        runner.applyAction(handler = untargeted, action = action, tick = tick)
                      case (_, entity) => entity.foreach(runner.enqueueCommand(_, Command(action)))
                    }
                    Outcome.Accepted
                }
            }
        }
    }
}

object Simulation {
  val BehaviorVersion: Int = 1

  def create(
    module: GameModule,
    seed: Long,
    spaces: Seq[SpaceId],
    settings: SimulationSettings,
    maps: SortedMap[SpaceId, MapContent] = SortedMap.empty
  ): Simulation = {
    validate(module, spaces)
    require(
      maps.keySet.forall(spaces.contains),
      s"Maps of spaces [${maps.keySet.map(_.value).mkString(", ")}] must belong to spaces [${spaces.map(_.value).mkString(", ")}]"
    )
    val registry = EntityTypeRegistry(module.entityTypes)
    val layers = LayerRegistry(module.tileLayers)
    val store = EntityStore(registry, settings.initialCapacity)
    val schedulers = SortedMap.from(
      spaces.map(_ -> Scheduler(wheelSize = settings.wheelSize, start = Tick(0L), initialCapacity = settings.initialCapacity))
    )
    val stores = maps.map((space, content) => space -> MapStore(content, layers))
    val simulation = new Simulation(
      module = module,
      seed = seed,
      registry = registry,
      store = store,
      schedulers = schedulers,
      maps = stores,
      undo = SortedMap.empty,
      movement = SortedMap.empty,
      settings = settings,
      start = Tick(0L)
    )
    maps.foreach((space, content) => simulation.runners(space).placeStructures(content.structures, Tick(0L)))
    simulation.runners.values.foreach(_.initialize(Tick(0L))(module.initialize))
    simulation
  }

  def restore(module: GameModule, state: SimulationState, settings: SimulationSettings): Simulation = {
    validate(module, state.spaces.map(_.space))
    requireCanonical(entries = "The spaces", values = state.spaces.map(_.space))
    val registry = EntityTypeRegistry(module.entityTypes)
    requireUnique(kind = "entity type state", values = state.entityTypes.map(_.name))
    val types = state.entityTypes.map { typeState =>
      require(registry.byName.contains(typeState.name), s"Entity type [${typeState.name}] is not registered")
      requireCanonical(entries = s"The entities of entity type [${typeState.name}]", values = typeState.entities)
      (registry.byName(typeState.name), typeState)
    }
    val typed = types.flatMap((entityType, typeState) => typeState.entities.map(_ -> registry.indexOf(entityType))).sortBy(_._1)
    val located = state.spaces.flatMap(space => space.entities.map(_ -> space.space)).sortBy(_._1)
    requireUnique(kind = "entity", values = typed.map(_._1.value))
    require(located.map(_._1) == typed.map(_._1), "Each entity must belong to exactly one entity type and one space")
    val store = EntityStore.restore(
      registry = registry,
      allocator = state.allocator,
      entities = typed.zip(located).map { case ((id, typeIndex), (_, space)) => (id, typeIndex, space) },
      initialCapacity = settings.initialCapacity
    )
    types.foreach((entityType, typeState) =>
      ColumnStates.write(store = store, entityType = entityType, state = typeState, entities = typeState.entities)
    )
    state.spaces.foreach(space => validateUndo(registry = registry, store = store, space = space, tick = state.tick))
    val schedulers = SortedMap.from(
      state.spaces.map(space => space.space -> restoreScheduler(state = space, tick = state.tick, settings = settings))
    )
    val layers = LayerRegistry(module.tileLayers)
    val maps =
      SortedMap.from(state.spaces.flatMap(space => space.map.map(stored => space.space -> MapStore.restore(stored, layers))))
    val undo = SortedMap.from(state.spaces.map(space => space.space -> space.undo))
    val movement = SortedMap.from(state.spaces.flatMap(space => space.movement.map(space.space -> _)))
    val simulation = new Simulation(
      module = module,
      seed = state.seed,
      registry = registry,
      store = store,
      schedulers = schedulers,
      maps = maps,
      undo = undo,
      movement = movement,
      settings = settings,
      start = state.tick
    )
    simulation.runners.values.foreach(_.rebuild(state.tick))
    simulation
  }

  private def validateUndo(registry: EntityTypeRegistry, store: EntityStore, space: SimulationState.Space, tick: Tick): Unit = {
    require(
      space.undo.isEmpty || space.map.isDefined,
      s"Space [${space.space.value}] has no map but [${space.undo.size}] undo records"
    )
    space.undo.foreach { record =>
      require(
        record.tick.value < tick.value,
        s"Undo record [${record.player.value}/${record.sequence}] of space [${space.space.value}] is from tick [${record.tick.value}], not before the state's tick [${tick.value}]"
      )
      record.created.filter(store.isAlive).foreach { id =>
        require(
          store.spaceOf(id) == space.space && store.typeOf(id).placement.isDefined,
          s"Undo record [${record.player.value}/${record.sequence}] of space [${space.space.value}] lists entity [${id.value}], which is not placed in that space"
        )
      }
    }
    space.undo.flatMap(_.removed).foreach { removed =>
      require(
        registry.byName.get(removed.name).exists(_.placement.isDefined),
        s"Undo records of space [${space.space.value}] contain entity type [${removed.name}], which is not placeable"
      )
      ColumnStates.check(store = store, entityType = registry.byName(removed.name), state = removed)
      ColumnStates.candidates(registry, removed).foreach { candidate =>
        candidate.entityType.placement.foreach(_.oriented(candidate.variant, candidate.orientation))
      }
    }
  }

  private def validate(module: GameModule, spaces: Seq[SpaceId]): Unit = {
    require(
      module.apiVersion == EngineApi.Version,
      s"Module [${module.id.value}] targets engine API version [${module.apiVersion}] but this engine provides [${EngineApi.Version}]"
    )
    require(module.schemaVersion > 0 && module.behaviorVersion > 0, s"Module [${module.id.value}] versions must be positive")
    require(spaces.nonEmpty, "At least one space is required")
    require(spaces.diff(spaces.distinct).isEmpty, s"Duplicate spaces found: [${spaces.diff(spaces.distinct).mkString(", ")}]")
    requireUnique(kind = "action kind", values = module.actionHandlers.map(_.kind.name))
    requireUnique(kind = "random purpose", values = module.randomPurposes.map(_.name))
    requireUnique(kind = "random purpose key", values = module.randomPurposes.map(_.key))
    module.migrations.foreach { migration =>
      require(
        migration.fromSchema >= 1 && migration.fromSchema < module.schemaVersion,
        s"Migration from schema [${migration.fromSchema}] of module [${module.id.value}] is outside of [1, ${module.schemaVersion})"
      )
    }
    requireUnique(kind = "migration schema", values = module.migrations.map(_.fromSchema))
    require(
      module.entityTypes.forall(_.movement.isEmpty) || module.pathingSettings.budget > 0,
      s"Module [${module.id.value}] has mobile entity types, so its pathing budget must be positive"
    )
  }

  private def restoreScheduler(state: SimulationState.Space, tick: Tick, settings: SimulationSettings): Scheduler = {
    requireCanonical(entries = s"The entities of space [${state.space.value}]", values = state.entities)
    requireCanonical(entries = s"The wake-ups of space [${state.space.value}]", values = state.wakes.map(_._1))
    requireCanonical(entries = s"The notifications of space [${state.space.value}]", values = state.notified)
    val scheduler = Scheduler(wheelSize = settings.wheelSize, start = tick, initialCapacity = settings.initialCapacity)
    val members = SortedSet.from(state.entities)
    def member(id: EntityId): EntityId = {
      require(members.contains(id), s"Entity [${id.value}] is not in space [${state.space.value}]")
      id
    }
    state.wakes.foreach((id, wake) => scheduler.request(member(id), WakeRequest.at(wake)))
    state.notified.foreach(id => scheduler.notify(member(id)))
    scheduler
  }

  private def requireCanonical[A](entries: String, values: Seq[A])(using Ordering[A]): Unit =
    require(values == values.sorted.distinct, s"$entries must be in increasing order without duplicates")

  private def requireUnique[A](kind: String, values: Seq[A]): Unit =
    require(
      values.diff(values.distinct).isEmpty,
      s"Duplicate [$kind] values found: [${values.diff(values.distinct).mkString(", ")}]"
    )
}
