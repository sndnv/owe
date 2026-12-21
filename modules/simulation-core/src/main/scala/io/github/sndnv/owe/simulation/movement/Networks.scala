package io.github.sndnv.owe.simulation.movement

import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.map.MapSize
import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.api.map.TileRectangle
import io.github.sndnv.owe.api.movement.NetworkId
import io.github.sndnv.owe.simulation.map.MapStore

import scala.collection.immutable.SortedMap
import scala.collection.mutable

final class Networks(
  size: MapSize,
  registry: MovementRegistry,
  tiles: MovementTiles,
  sourcesOf: EntityId => Vector[TileCoordinate],
  nearby: (Int, TileRectangle) => Vector[EntityId]
) {
  private val graphs: SortedMap[Int, NetworkGraph] =
    SortedMap.from(registry.networkLayers.map(layer => layer -> NetworkGraph(size = size, layer = layer, tiles = tiles)))
  private val changes: SortedMap[Int, mutable.TreeSet[TileCoordinate]] =
    SortedMap.from(registry.networkLayers.map(_ -> mutable.TreeSet.empty[TileCoordinate]))
  private val members: SortedMap[Int, mutable.TreeMap[Int, mutable.TreeSet[EntityId]]] =
    SortedMap.from(registry.networkLayers.map(_ -> mutable.TreeMap.empty[Int, mutable.TreeSet[EntityId]]))
  private val entries: mutable.TreeMap[EntityId, Networks.Entry] = mutable.TreeMap.empty
  private val placedEntities: mutable.TreeMap[EntityId, MovementRegistry.Reach] = mutable.TreeMap.empty
  private val movedEntities: mutable.TreeMap[EntityId, MovementRegistry.Reach] = mutable.TreeMap.empty
  private val removedEntities: mutable.TreeSet[EntityId] = mutable.TreeSet.empty

  def changed(layers: Vector[Int], tile: TileCoordinate): Unit =
    layers.foreach(layer => changes.get(layer).foreach(_ += tile))

  def placed(id: EntityId, typeIndex: Int): Unit =
    registry.attachments(typeIndex).foreach(placedEntities(id) = _)

  def moved(id: EntityId, typeIndex: Int): Unit =
    registry.attachments(typeIndex).foreach(movedEntities(id) = _)

  def removed(id: EntityId, typeIndex: Int): Unit =
    registry.attachments(typeIndex).foreach { _ =>
      placedEntities -= id
      movedEntities -= id
      removedEntities += id
    }

  def isSettled: Boolean =
    changes.values.forall(_.isEmpty) && placedEntities.isEmpty && movedEntities.isEmpty && removedEntities.isEmpty

  def refresh(): Networks.Refreshed = {
    removedEntities.foreach(id => entries.remove(id).foreach(detach(id, _)))
    val updates = mutable.TreeMap.empty[EntityId, (MovementRegistry.Reach, Boolean)]
    val rebuilt = Vector.newBuilder[(Int, Int)]
    def recheck(ids: Iterable[EntityId]): Unit =
      ids.foreach(id => updates(id) = (entries(id).reach, false))
    graphs.foreach { (layer, graph) =>
      val pending = changes(layer)
      if (pending.nonEmpty) {
        val change = graph.rebuild(pending.toVector)
        rebuilt ++= change.touched.map(layer -> _)
        change.relabelled.foreach(key => members(layer).remove(key).foreach(recheck))
        change.shifted.foreach(key => members(layer).get(key).foreach(recheck))
        registry.attachedTypes(layer).foreach { typeIndex =>
          registry.attachments(typeIndex).foreach { reach =>
            pending.foreach(tile =>
              nearby(typeIndex, MapStore.around(size = size, tile = tile, margin = reach.margin))
                .foreach(updates(_) = (reach, true))
            )
          }
        }
        pending.clear()
      }
    }
    (placedEntities ++ movedEntities).foreach((id, reach) => updates(id) = (reach, true))
    updates.keys.foreach(id => entries.get(id).foreach(detach(id, _)))
    val notified = updates.toVector.flatMap { case (id, (reach, rescan)) =>
      val previous = entries.get(id)
      val graph = graphs(reach.layer)
      val attached =
        if (rescan) reachable(reach = reach, sources = sourcesOf(id), isNetwork = tiles.classAt(reach.layer, _) != 0)
        else entries(id).tiles
      val key = attached.headOption.fold(NetworkGraph.Unlabelled)(graph.keyAt)
      val network = attached.headOption.fold(NetworkId.Empty)(tile => NetworkId(graph.networkAt(tile)))
      attached.headOption.foreach(_ => members(reach.layer).getOrElseUpdate(key, mutable.TreeSet.empty) += id)
      entries(id) = Networks.Entry(reach = reach, tiles = attached, key = key, network = network)
      previous.filter(_.network != network).map(_ => id)
    }
    placedEntities.clear()
    movedEntities.clear()
    removedEntities.clear()
    Networks.Refreshed(notified = notified, rebuilt = rebuilt.result())
  }

  def keysAt(tile: TileCoordinate): Vector[(Int, Int)] =
    graphs.toVector.map((layer, graph) => layer -> graph.keyAt(tile)).filter(_._2 != NetworkGraph.Unlabelled)

  def reachable(
    reach: MovementRegistry.Reach,
    sources: Vector[TileCoordinate],
    isNetwork: TileCoordinate => Boolean
  ): Vector[TileCoordinate] =
    if (sources.isEmpty) Vector.empty
    else {
      val left = Math.max(0, sources.map(_.x).min - reach.radius)
      val top = Math.max(0, sources.map(_.y).min - reach.radius)
      val right = Math.min(size.width - 1, sources.map(_.x).max + reach.radius)
      val bottom = Math.min(size.height - 1, sources.map(_.y).max + reach.radius)
      (for {
        y <- top to bottom
        x <- left to right
      } yield TileCoordinate(x = x, y = y)).toVector.filter { tile =>
        isNetwork(tile) && sources.exists(reach.metric.between(_, tile) <= reach.distance)
      }
    }

  def graphOf(layer: Int): NetworkGraph = {
    requireSettled()
    graphs(layer)
  }

  def attachmentsOf(id: EntityId): Vector[TileCoordinate] =
    entryOf(id).tiles

  def networkOf(id: EntityId): NetworkId =
    entryOf(id).network

  def networks: Vector[Vector[Int]] = {
    requireSettled()
    graphs.values.toVector.map(_.networks)
  }

  def junctions: Vector[(String, TileCoordinate, Vector[NetworkGraph.Link])] = {
    requireSettled()
    graphs.toVector.flatMap((layer, graph) => graph.junctions.map((tile, links) => (registry.layers(layer).name, tile, links)))
  }

  def attachments: Vector[(EntityId, Vector[TileCoordinate], NetworkId)] = {
    requireSettled()
    entries.toVector.map((id, entry) => (id, entry.tiles, entry.network))
  }

  def memberships: Vector[(String, TileCoordinate, Vector[EntityId])] = {
    requireSettled()
    members.toVector.flatMap { (layer, buckets) =>
      buckets.toVector.map((key, ids) => (registry.layers(layer).name, TileCoordinate.fromValue(key), ids.toVector))
    }
  }

  private def entryOf(id: EntityId): Networks.Entry = {
    requireSettled()
    entries.getOrElse(id, throw IllegalArgumentException(s"Entity [${id.value}] has no attachment"))
  }

  private def requireSettled(): Unit =
    if (!isSettled) throw IllegalStateException("Network changes are pending")

  private def detach(id: EntityId, entry: Networks.Entry): Unit = {
    val layerMembers = members(entry.reach.layer)
    layerMembers.get(entry.key).foreach { bucket =>
      bucket -= id
      if (bucket.isEmpty) layerMembers -= entry.key
    }
  }
}

object Networks {
  final case class Entry(reach: MovementRegistry.Reach, tiles: Vector[TileCoordinate], key: Int, network: NetworkId)

  final case class Refreshed(notified: Vector[EntityId], rebuilt: Vector[(Int, Int)])
}
