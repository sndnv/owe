package io.github.sndnv.owe.simulation.tick

import io.github.sndnv.owe.api.core.SpaceId
import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.entity.EntityContext
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.entity.EntityType
import io.github.sndnv.owe.api.entity.Message
import io.github.sndnv.owe.api.entity.Phase
import io.github.sndnv.owe.api.entity.WakeRequest
import io.github.sndnv.owe.api.entity.column.Column
import io.github.sndnv.owe.api.entity.column.ColumnWriter
import io.github.sndnv.owe.api.event.Event
import io.github.sndnv.owe.api.event.EventHandler
import io.github.sndnv.owe.api.random.RandomPurpose
import io.github.sndnv.owe.api.system.SimulationSystem
import io.github.sndnv.owe.api.system.SystemStage
import io.github.sndnv.owe.api.system.SystemView
import io.github.sndnv.owe.simulation.log.LogSink
import io.github.sndnv.owe.simulation.scheduling.Scheduler
import io.github.sndnv.owe.simulation.store.EntityStore
import io.github.sndnv.owe.simulation.store.EntityTypeRegistry

import scala.collection.mutable

final class RunnerFixture(partitions: Int = 1, seed: Long = 1L) {
  val trace: mutable.ListBuffer[String] = mutable.ListBuffer.empty
  var onUpdate: (EntityType, EntityContext.Update) => WakeRequest = (_, _) => WakeRequest.Never
  var onReceive: (EntityType, EntityContext.Receive, EntityId, Message) => Unit = (_, _, _, _) => ()
  var systems: Seq[SimulationSystem[?]] = Seq.empty
  var handlers: Seq[EventHandler] = Seq.empty
  var purposes: Seq[RandomPurpose] = Seq(RandomPurpose("test-purpose"), RandomPurpose("scenario"))
  var sink: LogSink = LogSink.Silent

  abstract class Recording(typeName: String, typePhase: Phase) extends EntityType(typeName, typePhase) {
    val value: Column.OfInt = intColumn("value")
    val peer: Column.OfEntityId = entityColumn("peer")
    val score: Column.OfInt = intColumn("score", ColumnWriter.Systems)

    override def update(context: EntityContext.Update): WakeRequest = {
      trace += s"update ${context.tick.value} $name ${context.self.index}"
      onUpdate(this, context)
    }

    override def receive(context: EntityContext.Receive, source: EntityId, message: Message): Unit = {
      trace += s"receive ${context.tick.value} $name ${context.self.index} from ${source.index}: $message"
      onReceive(this, context, source, message)
    }
  }

  object Ground extends Recording(typeName = "ground", typePhase = Phase.Terrain)
  object House extends Recording(typeName = "house", typePhase = Phase.Buildings)
  object Shop extends Recording(typeName = "shop", typePhase = Phase.Buildings)
  object Walker extends Recording(typeName = "walker", typePhase = Phase.Walkers)

  object Depot extends EntityType(name = "depot", phase = Phase.Terrain) {
    val count: Column.OfInt = intColumn("count")
    val rate: Column.OfFixed = fixedColumn("rate")
    val total: Column.OfLong = longColumn("total")
    val since: Column.OfTick = tickColumn("since")
    val owner: Column.OfEntityId = entityColumn("owner")
    val open: Column.OfBoolean = booleanColumn("open")

    override def update(context: EntityContext.Update): WakeRequest = onUpdate(this, context)
  }

  object Ledger extends EntityType(name = "ledger", phase = Phase.Terrain) {
    val count: Column.OfInt = intColumn("count", ColumnWriter.Systems)
    val rate: Column.OfFixed = fixedColumn("rate", ColumnWriter.Systems)
    val total: Column.OfLong = longColumn("total", ColumnWriter.Systems)
    val since: Column.OfTick = tickColumn("since", ColumnWriter.Systems)
    val owner: Column.OfEntityId = entityColumn("owner", ColumnWriter.Systems)
    val open: Column.OfBoolean = booleanColumn("open", ColumnWriter.Systems)

    override def update(context: EntityContext.Update): WakeRequest = WakeRequest.Never
  }

  object Silent extends EntityType(name = "silent", phase = Phase.Walkers) {
    override def update(context: EntityContext.Update): WakeRequest = WakeRequest.Never
  }

  final class TestSystem(systemName: String, systemStage: SystemStage, systemCadence: Long = 1L, systemOffset: Long = 0L)(
    commitBody: SystemView.Commit => Unit = _ => ()
  ) extends SimulationSystem[String](systemName, systemStage, systemCadence, systemOffset) {
    override def compute(context: SystemView.Compute): String = s"$systemName@${context.tick.value}"

    override def commit(context: SystemView.Commit, result: String): Unit = {
      trace += s"system $result"
      commitBody(context)
    }
  }

  final class TestHandler(handlerName: String)(body: (SystemView.Commit, Event) => Unit = (_, _) => ()) extends EventHandler {
    override val name: String = handlerName

    override def handle(context: SystemView.Commit, event: Event): Unit = {
      trace += s"handle $handlerName ${context.tick.value}: $event"
      body(context, event)
    }
  }

  val space: SpaceId = SpaceId(0)
  val registry: EntityTypeRegistry = EntityTypeRegistry(Seq(Ground, Depot, Ledger, House, Shop, Walker, Silent))
  val store: EntityStore = EntityStore(registry, initialCapacity = 4)
  val scheduler: Scheduler = Scheduler(wheelSize = 8, start = Tick(0L), initialCapacity = 4)
  lazy val runner: TickRunner = TickRunner(registry, store, scheduler, space, seed, partitions, systems, handlers, purposes, sink)

  def create(entityType: EntityType, wake: WakeRequest = WakeRequest.at(Tick(0L))): EntityId = {
    val id = store.spawn(entityType, space)
    scheduler.request(id, wake)
    id
  }

  def runTicks(ticks: Range): Unit =
    ticks.foreach(tick => runner.run(Tick(tick.toLong)))
}

object RunnerFixture {
  final case class Note(text: String) extends Message

  final case class Signal(text: String) extends Event
}
