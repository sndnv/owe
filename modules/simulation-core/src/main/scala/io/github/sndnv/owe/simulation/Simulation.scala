package io.github.sndnv.owe.simulation

import io.github.sndnv.owe.api.core.SpaceId
import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.entity.EntityType
import io.github.sndnv.owe.api.entity.WakeRequest
import io.github.sndnv.owe.api.entity.column.Column
import io.github.sndnv.owe.api.input.ActionHandler
import io.github.sndnv.owe.api.input.Command
import io.github.sndnv.owe.api.input.InputAction
import io.github.sndnv.owe.api.input.InputResult
import io.github.sndnv.owe.api.input.Outcome
import io.github.sndnv.owe.api.input.Payload
import io.github.sndnv.owe.api.input.PlayerId
import io.github.sndnv.owe.api.input.Rejection
import io.github.sndnv.owe.api.module.EngineApi
import io.github.sndnv.owe.api.module.GameModule
import io.github.sndnv.owe.api.module.migration.ColumnState
import io.github.sndnv.owe.api.module.migration.EntityTypeState
import io.github.sndnv.owe.api.system.SystemView
import io.github.sndnv.owe.simulation.scheduling.Scheduler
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
      sink = settings.logSink
    )
  }
  private val handlers: SortedMap[String, ActionHandler] =
    SortedMap.from(module.actionHandlers.map(handler => handler.kind.name -> handler))
  private val received: mutable.TreeSet[(PlayerId, Long)] = mutable.TreeSet.empty
  private var current: Long = start.value
  private var submitted: Boolean = false

  def tick: Tick = Tick(current)

  def submit(inputs: Seq[InputAction]): Seq[InputResult] = {
    inputs.foreach { action =>
      require(action.tick == tick, s"Input for tick [${action.tick.value}] submitted during tick [$current]")
    }
    submitted = true
    inputs.sortBy(action => (action.player, action.sequence)).map { action =>
      val result =
        if (received.add((action.player, action.sequence))) outcome(action)
        else Outcome.Rejected(Rejection.Engine.DuplicateInput)
      InputResult(action.player, action.sequence, result)
    }
  }

  def step(observer: TickObserver = TickObserver.Silent): Unit = {
    runners.values.foreach(_.run(tick, observer))
    current += 1L
    submitted = false
    received.clear()
  }

  def inspect[A](space: SpaceId)(read: SystemView => A): A = {
    require(runners.contains(space), s"Space [${space.value}] does not exist")
    runners(space).inspect(tick)(read)
  }

  def snapshot(): SimulationState = {
    require(!submitted, s"A snapshot cannot be taken between submitting inputs and stepping tick [$current]")
    val alive = store.alive
    SimulationState(
      tick = tick,
      seed = seed,
      allocator = store.allocatorState,
      spaces = schedulers.toVector.map { (space, scheduler) =>
        SimulationState.Space(space, alive.filter(store.spaceOf(_) == space), scheduler.wakes, scheduler.notifications)
      },
      entityTypes = registry.types.zipWithIndex.map { (entityType, typeIndex) =>
        val entities = alive.filter(store.typeIndexOf(_) == typeIndex)
        EntityTypeState(entityType.name, entities, entityType.columns.toVector.map(columnState(_, entities)))
      }
    )
  }

  private def columnState(column: Column, entities: Vector[EntityId]): ColumnState =
    column match {
      case column: Column.OfInt      => ColumnState.IntValues(column.name, entities.map(store.get(column, _)))
      case column: Column.OfFixed    => ColumnState.FixedValues(column.name, entities.map(store.get(column, _)))
      case column: Column.OfLong     => ColumnState.LongValues(column.name, entities.map(store.get(column, _)))
      case column: Column.OfTick     => ColumnState.TickValues(column.name, entities.map(store.get(column, _)))
      case column: Column.OfEntityId => ColumnState.EntityIdValues(column.name, entities.map(store.get(column, _)))
      case column: Column.OfBoolean  => ColumnState.BooleanValues(column.name, entities.map(store.get(column, _)))
    }

  private def outcome(action: InputAction): Outcome =
    action.payload match {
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
                runner.validateAction(handler, action, tick) match {
                  case Some(rejection) => Outcome.Rejected(rejection)
                  case None            =>
                    (handler, target) match {
                      case (untargeted: ActionHandler.Untargeted, _) => runner.applyAction(untargeted, action, tick)
                      case (_, entity)                               => entity.foreach(runner.enqueueCommand(_, Command(action)))
                    }
                    Outcome.Accepted
                }
            }
        }
    }
}

object Simulation {
  val BehaviorVersion: Int = 1

  def create(module: GameModule, seed: Long, spaces: Seq[SpaceId], settings: SimulationSettings): Simulation = {
    validate(module, spaces)
    val registry = EntityTypeRegistry(module.entityTypes)
    val store = EntityStore(registry, settings.initialCapacity)
    val schedulers = SortedMap.from(spaces.map(_ -> Scheduler(settings.wheelSize, Tick(0L), settings.initialCapacity)))
    val simulation = new Simulation(module, seed, registry, store, schedulers, settings, Tick(0L))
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
    types.foreach((entityType, typeState) => restoreColumns(store, entityType, typeState))
    val schedulers = SortedMap.from(state.spaces.map(space => space.space -> restoreScheduler(space, state.tick, settings)))
    new Simulation(module, state.seed, registry, store, schedulers, settings, state.tick)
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
  }

  private def restoreColumns(store: EntityStore, entityType: EntityType, state: EntityTypeState): Unit = {
    val declared = entityType.columns.sortBy(_.name)
    val saved = state.columns.sortBy(_.name)
    require(
      saved.map(_.name) == declared.map(_.name),
      s"Saved columns [${saved.map(_.name).mkString(", ")}] of entity type [${entityType.name}] do not match its columns [${declared.map(_.name).mkString(", ")}]"
    )
    declared.zip(saved).foreach((column, values) => restoreColumn(store, column, values, state.entities))
  }

  private def restoreColumn(store: EntityStore, column: Column, state: ColumnState, entities: Vector[EntityId]): Unit =
    (column, state) match {
      case (column: Column.OfInt, ColumnState.IntValues(_, values)) => write(column, entities, values)(store.set(column, _, _))
      case (column: Column.OfFixed, ColumnState.FixedValues(_, values)) =>
        write(column, entities, values)(store.set(column, _, _))
      case (column: Column.OfLong, ColumnState.LongValues(_, values)) => write(column, entities, values)(store.set(column, _, _))
      case (column: Column.OfTick, ColumnState.TickValues(_, values)) => write(column, entities, values)(store.set(column, _, _))
      case (column: Column.OfEntityId, ColumnState.EntityIdValues(_, values)) =>
        write(column, entities, values)(store.set(column, _, _))
      case (column: Column.OfBoolean, ColumnState.BooleanValues(_, values)) =>
        write(column, entities, values)(store.set(column, _, _))
      case _ =>
        throw IllegalArgumentException(
          s"Column [${column.owner.name}.${column.name}] does not match the saved kind [${state.productPrefix}]"
        )
    }

  private def write[A](column: Column, entities: Vector[EntityId], values: Vector[A])(assign: (EntityId, A) => Unit): Unit = {
    require(
      values.size == entities.size,
      s"Column [${column.owner.name}.${column.name}] has [${values.size}] values for [${entities.size}] entities"
    )
    entities.lazyZip(values).foreach(assign)
  }

  private def restoreScheduler(state: SimulationState.Space, tick: Tick, settings: SimulationSettings): Scheduler = {
    requireCanonical(entries = s"The entities of space [${state.space.value}]", values = state.entities)
    requireCanonical(entries = s"The wake-ups of space [${state.space.value}]", values = state.wakes.map(_._1))
    requireCanonical(entries = s"The notifications of space [${state.space.value}]", values = state.notified)
    val scheduler = Scheduler(settings.wheelSize, tick, settings.initialCapacity)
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
