package io.github.sndnv.owe.runtime.session

import io.github.sndnv.owe.api.core.SpaceId
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.map.MapSize
import io.github.sndnv.owe.api.map.TileLayer
import io.github.sndnv.owe.protocol.session.ChunkSummary
import io.github.sndnv.owe.protocol.session.DetailKind
import io.github.sndnv.owe.protocol.session.EntityRecord
import io.github.sndnv.owe.protocol.session.InspectedEntity
import io.github.sndnv.owe.protocol.session.LoopState
import io.github.sndnv.owe.protocol.session.Rectangle
import io.github.sndnv.owe.protocol.session.Snapshot
import io.github.sndnv.owe.protocol.session.Subscribe
import io.github.sndnv.owe.protocol.session.Text
import io.github.sndnv.owe.simulation.Simulation

import scala.collection.immutable.SortedMap
import scala.collection.immutable.SortedSet
import scala.collection.mutable

private[session] final class SessionState(val link: Link, val capabilities: Set[SessionHub.Capability]) {
  private var held: SortedMap[Long, EntityRecord] = SortedMap.empty
  private var examined: SortedMap[Long, InspectedEntity] = SortedMap.empty
  private val versions: mutable.TreeMap[Int, Long] = mutable.TreeMap.empty
  private val counted: mutable.TreeMap[Int, ChunkSummary] = mutable.TreeMap.empty
  private val unacknowledged: mutable.Queue[Long] = mutable.Queue.empty
  private var previous: Option[Long] = None
  private var sentAt: Long = 0L
  private var shown: Option[LoopState] = None

  val outstanding: mutable.TreeSet[Long] = mutable.TreeSet.empty
  val totals: PerformanceTotals = PerformanceTotals()

  var greeted: Boolean = false
  var language: String = SessionState.DefaultLanguage
  var subscription: Option[SessionState.Subscription] = None
  var owed: Boolean = false
  var inspected: SortedSet[EntityId] = SortedSet.empty
  var traced: SortedSet[EntityId] = SortedSet.empty

  def subscribe(subscription: SessionState.Subscription): Unit = {
    this.subscription = Some(subscription)
    forget()
  }

  def reset(): Unit = {
    forget()
    unacknowledged.clear()
  }

  private def forget(): Unit = {
    held = SortedMap.empty
    examined = SortedMap.empty
    versions.clear()
    counted.clear()
    previous = None
  }

  def acknowledge(tick: Long): Unit = unacknowledged.dequeueWhile(_ <= tick): Unit

  def hasRoom(window: Int): Boolean = unacknowledged.size < window

  def due(now: Long, rate: Int): Boolean = now - sentAt >= SessionState.Second / rate

  def shows(loop: LoopState): Boolean = shown.contains(loop)

  def snapshot(
    simulation: Simulation,
    subscription: SessionState.Subscription,
    loop: LoopState,
    hud: Seq[Text],
    now: Long
  ): Snapshot = {
    val space = subscription.space
    val area = simulation.inspect(space)(_.mapSize).flatMap(size => Replication.clip(subscription.viewport, size).map(size -> _))
    val chunks = area.toVector.flatMap((size, clipped) => Replication.chunksOf(size, clipped).map(size -> _))
    val chunked = subscription.detail.isDetailKindChunks
    val here = inspected.filter(entity => simulation.spaceOf(entity).contains(space))
    val visible =
      if (chunked) SortedMap.empty[Long, EntityRecord]
      else
        area.fold(SortedMap.empty[Long, EntityRecord]) { (_, clipped) =>
          Replication.entities(simulation = simulation, space = space, area = clipped)
        }
    val current = visible ++ Replication.records(simulation = simulation, space = space, entities = here)
    val fields = Replication.inspected(simulation = simulation, space = space, entities = here)
    val base = Snapshot(
      tick = simulation.tick.value,
      baseTick = previous.getOrElse(0L),
      space = space.value,
      loop = Some(loop),
      upserts = current.values.filterNot(record => held.get(record.id).contains(record)).toVector,
      removals = (held.keySet ++ examined.keySet).filterNot(id => current.contains(id) || fields.contains(id)).toVector,
      inspected = fields.values.filterNot(record => examined.get(record.id).contains(record)).toVector,
      hud = hud,
      full = previous.isEmpty,
      uninspected = examined.keySet.filter(id => current.contains(id) && !fields.contains(id)).toVector
    )
    held = current
    examined = fields
    val snapshot =
      if (chunked) base.copy(summaries = summaries(simulation = simulation, space = space, chunks = chunks))
      else
        base.copy(
          chunks = chunks.flatMap { (size, chunk) =>
            val version = simulation.chunkVersion(space = space, chunk = chunk)
            Option.when(!versions.get(chunk).contains(version)) {
              versions.update(chunk, version)
              Replication.chunk(
                simulation = simulation,
                space = space,
                size = size,
                chunk = chunk,
                version = version,
                overlays = subscription.overlays
              )
            }
          }
        )
    previous = Some(snapshot.tick)
    sentAt = now
    shown = Some(loop)
    unacknowledged.enqueue(snapshot.tick)
    snapshot
  }

  private def summaries(simulation: Simulation, space: SpaceId, chunks: Vector[(MapSize, Int)]): Vector[ChunkSummary] =
    chunks.flatMap { (size, chunk) =>
      val summary = Replication.summary(simulation = simulation, space = space, size = size, chunk = chunk)
      Option.when(!counted.get(chunk).contains(summary)) {
        counted.update(chunk, summary)
        summary
      }
    }
}

private[session] object SessionState {
  val DefaultLanguage: String = "en"

  val Second: Long = 1000000000L

  final case class Subscription(space: SpaceId, viewport: Rectangle, overlays: Vector[TileLayer], detail: DetailKind, rate: Int)

  object Subscription {
    def from(simulation: Simulation, subscribe: Subscribe, maxRate: Int): Either[SessionRejection, Subscription] = {
      val layers = simulation.module.tileLayers
      val overlays = subscribe.overlays.toVector.flatMap(name => layers.find(_.name == name))
      for {
        space <- simulation.spaces.find(_.value == subscribe.space).toRight(SessionRejection.UnknownSpace)
        viewport <- subscribe.viewport.filter(valid).toRight(SessionRejection.InvalidViewport)
        _ <- Either.cond(subscribe.rate >= 1 && subscribe.rate <= maxRate, (), SessionRejection.InvalidRate)
        _ <- Either.cond(
          subscribe.detail.isDetailKindTiles || subscribe.detail.isDetailKindChunks,
          (),
          SessionRejection.InvalidDetail
        )
        _ <- Either.cond(
          overlays.size == subscribe.overlays.size && subscribe.overlays.distinct.size == subscribe.overlays.size,
          (),
          SessionRejection.UnknownOverlay
        )
      } yield Subscription(
        space = space,
        viewport = viewport,
        overlays = overlays,
        detail = subscribe.detail,
        rate = subscribe.rate
      )
    }

    private def valid(viewport: Rectangle): Boolean =
      viewport.width >= 1 && viewport.width <= MapSize.MaxDimension &&
        viewport.height >= 1 && viewport.height <= MapSize.MaxDimension &&
        viewport.x >= -MapSize.MaxDimension && viewport.x <= MapSize.MaxDimension &&
        viewport.y >= -MapSize.MaxDimension && viewport.y <= MapSize.MaxDimension
  }
}
