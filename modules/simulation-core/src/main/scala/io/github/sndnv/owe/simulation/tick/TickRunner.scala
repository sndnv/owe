package io.github.sndnv.owe.simulation.tick

import io.github.sndnv.owe.api.core.SpaceId
import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.entity.Phase
import io.github.sndnv.owe.api.entity.WakeRequest
import io.github.sndnv.owe.api.event.Event
import io.github.sndnv.owe.api.event.EventHandler
import io.github.sndnv.owe.api.input.ActionHandler
import io.github.sndnv.owe.api.input.Command
import io.github.sndnv.owe.api.input.InputAction
import io.github.sndnv.owe.api.input.Rejection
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
import io.github.sndnv.owe.simulation.scheduling.ActiveSet
import io.github.sndnv.owe.simulation.scheduling.LongBuffer
import io.github.sndnv.owe.simulation.scheduling.Scheduler
import io.github.sndnv.owe.simulation.store.EntityStore
import io.github.sndnv.owe.simulation.store.EntityTypeRegistry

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
  sink: LogSink = LogSink.Silent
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
  private val updateContexts: Vector[BoundUpdateContext] =
    Vector.fill(partitions)(BoundUpdateContext(store, seed, purposes, sink))
  private val receiveContext: BoundReceiveContext = BoundReceiveContext(store, seed, purposes, sink)
  private val receiveOutbox: Outbox = Outbox()
  private val spawnContext: BoundSpawnContext = BoundSpawnContext(store)
  private val readContext: BoundReadContext = BoundReadContext(store, space, sink)
  private val setupContext: BoundSetupContext = BoundSetupContext(store, scheduler, space, spawnContext, sink)
  private val computeContext: BoundComputeContext = BoundComputeContext(store, space, seed, purposes, sink)
  private val commitContext: BoundCommitContext = BoundCommitContext(store, scheduler, space, spawnContext, sink)
  private val pending: mutable.ArrayBuffer[Outbox.Envelope] = mutable.ArrayBuffer.empty
  private val events: mutable.ArrayBuffer[Event] = mutable.ArrayBuffer.empty
  private val dying: mutable.ArrayBuffer[EntityId] = mutable.ArrayBuffer.empty
  private var commands: Int = 0

  def initialize(tick: Tick)(setup: SystemView.Setup => Unit): Unit = {
    setupContext.bind(tick)
    try setup(setupContext)
    finally setupContext.unbind()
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
    commitContext.bind(tick, events, depth = 1, dying)
    try handler.apply(commitContext, action)
    finally commitContext.unbind()
  }

  def enqueueCommand(target: EntityId, command: Command): Unit = {
    pending += Outbox.Envelope(target, EntityId.Empty, commands, command)
    commands += 1
  }

  def run(tick: Tick, observer: TickObserver = TickObserver.Silent): Unit = {
    observe(observer, TickStage.Activation)(groupByType(scheduler.activate(tick)))
    observe(observer, TickStage.StartSystems)(runSystems(SystemStage.Start, tick))
    phaseStages.foreach { (phase, systemStage, updateStage, systemsStage) =>
      observe(observer, updateStage) {
        val updated = update(phase, tick)
        merge()
        updated
      }
      observe(observer, systemsStage)(runSystems(systemStage, tick))
    }
    observe(observer, TickStage.Delivery) {
      val delivered = deliver(tick)
      applyDeaths()
      delivered
    }
    observe(observer, TickStage.EndSystems)(runSystems(SystemStage.End, tick))
    observe(observer, TickStage.Events) {
      val handled = flushEvents(tick)
      applyDeaths()
      handled
    }
  }

  private def observe(observer: TickObserver, stage: TickStage)(body: => Int): Unit = {
    observer.started(space, stage)
    observer.finished(space, stage, body)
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
          context.bind(id, tick, space, phase, outbox)
          val wake =
            try entityType.update(context)
            finally context.unbind()
          outbox.addWake(id, wake)
        }
      }
    }
    typesByPhase(phase.ordinal).map(activeByType(_).size).sum
  }

  private def merge(): Unit = {
    outboxes.flatMap(_.spawns).sortBy(request => (request.source, request.sequence)).foreach { request =>
      val id = store.spawn(request.entityType, space)
      spawnContext.bind(id)
      try request.initializer(spawnContext)
      finally spawnContext.unbind()
      scheduler.request(id, request.wake)
    }
    events ++= outboxes.flatMap(_.events).sortBy(record => (record.source, record.sequence)).map(_.event)
    outboxes.foreach { outbox =>
      (0 until outbox.wakeIds.size).foreach { position =>
        scheduler.request(EntityId.fromValue(outbox.wakeIds(position)), WakeRequest.fromValue(outbox.wakeRequests(position)))
      }
      pending ++= outbox.messages
      dying ++= outbox.despawns
      outbox.clear()
    }
  }

  private def deliver(tick: Tick): Int = {
    pending.sortInPlaceBy(envelope => (envelope.target, envelope.source, envelope.sequence))
    var delivered = 0
    var position = 0
    while (position < pending.size) {
      val target = pending(position).target
      var end = position
      while (end < pending.size && pending(end).target == target) end += 1
      if (store.isAlive(target)) {
        val entityType = store.typeOf(target)
        receiveContext.bind(target, tick, space, receiveOutbox)
        try
          (position until end).foreach(index => entityType.receive(receiveContext, pending(index).source, pending(index).message))
        finally receiveContext.unbind()
        scheduler.notify(target)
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
    due.foreach((system, index) => runSystem(system, index, tick))
    due.size
  }

  private def runSystem[R](system: SimulationSystem[R], index: Int, tick: Tick): Unit = {
    computeContext.bind(tick, index)
    val result =
      try system.compute(computeContext)
      finally computeContext.unbind()
    commitContext.bind(tick, events, depth = 1, dying)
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
          commitContext.bind(tick, emitted, depth + 1, dying)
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
    dying.sorted.distinct.foreach { id =>
      scheduler.cancel(id)
      store.despawn(id)
    }
    dying.clear()
  }

  private def requireUniqueNames(kind: String, names: Seq[String]): Unit = {
    require(names.forall(_.nonEmpty), s"The names of all [$kind] entries must not be empty")
    require(names.diff(names.distinct).isEmpty, s"Duplicate [$kind] names found: [${names.diff(names.distinct).mkString(", ")}]")
  }
}
