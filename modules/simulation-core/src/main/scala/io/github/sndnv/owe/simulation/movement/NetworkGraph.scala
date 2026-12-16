package io.github.sndnv.owe.simulation.movement

import io.github.sndnv.owe.api.map.MapSize
import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.simulation.map.MapContent
import io.github.sndnv.owe.simulation.map.MapStore

import java.util.Arrays
import scala.collection.mutable

final class NetworkGraph(size: MapSize, layer: Int, tiles: MovementTiles) {
  private val labels: Array[Int] = Array.fill(size.chunkCount * MapStore.ChunkTiles)(NetworkGraph.Unlabelled)
  private val marks: Array[Int] = new Array[Int](size.chunkCount * MapStore.ChunkTiles)
  private val nodes: mutable.TreeMap[TileCoordinate, Vector[NetworkGraph.Link]] = mutable.TreeMap.empty
  private var pass: Int = 0
  private var keys: Array[Int] = Array.empty

  def keyAt(tile: TileCoordinate): Int =
    labels(index(tile))

  def rankOf(key: Int): Int =
    Math.max(0, Arrays.binarySearch(keys, key) + 1)

  def networkAt(tile: TileCoordinate): Int =
    rankOf(keyAt(tile))

  def rebuild(changed: Vector[TileCoordinate]): NetworkGraph.Change = {
    val before = keys
    val seeds = (changed ++ changed.flatMap(neighbours)).distinct.sorted
    val removed = seeds.map(keyAt).filter(_ != NetworkGraph.Unlabelled).distinct.sorted
    changed.foreach { tile =>
      nodes -= tile
      labels(index(tile)) = NetworkGraph.Unlabelled
    }
    pass += 1
    val components = seeds.filter(isNetwork).flatMap(seed => Option.when(marks(index(seed)) != pass)(flood(seed)))
    components.foreach { component =>
      val key = component.head.value
      component.foreach { tile =>
        labels(index(tile)) = key
        nodes -= tile
      }
      connect(component)
    }
    val kept = before.filterNot(key => removed.contains(key))
    keys = (kept ++ components.map(_.head.value)).sorted
    NetworkGraph.Change(
      removed = removed,
      shifted = kept.toVector.filter(key => Arrays.binarySearch(before, key) != Arrays.binarySearch(keys, key))
    )
  }

  def directionsFrom(tile: TileCoordinate): Vector[Int] =
    NetworkGraph.Directions.filter(direction => step(tile, direction).exists(isNetwork))

  def stretch(origin: TileCoordinate, direction: Int): Vector[TileCoordinate] = {
    val found = Vector.newBuilder[TileCoordinate]
    var previous = origin
    var current = step(origin, direction).head
    found += current
    while (current != origin && !nodes.contains(current)) {
      val next = connections(current).filter(_ != previous).head
      previous = current
      current = next
      found += current
    }
    found.result()
  }

  def networks: Vector[Int] =
    MapContent.rowMajor(size).map(networkAt)

  def junctions: Vector[(TileCoordinate, Vector[NetworkGraph.Link])] =
    nodes.toVector

  private def flood(seed: TileCoordinate): Vector[TileCoordinate] = {
    val found = Vector.newBuilder[TileCoordinate]
    val pending = mutable.Stack(seed)
    marks(index(seed)) = pass
    while (pending.nonEmpty) {
      val tile = pending.pop()
      found += tile
      neighbours(tile).filter(next => isNetwork(next) && marks(index(next)) != pass).foreach { next =>
        marks(index(next)) = pass
        pending.push(next)
      }
    }
    found.result().sorted
  }

  private def connect(component: Vector[TileCoordinate]): Unit = {
    pass += 1
    val junctions = component.filter(isJunction)
    junctions.foreach(tile => marks(index(tile)) = pass)
    junctions.foreach(tile => nodes(tile) = linksOf(tile))
    component.foreach { tile =>
      if (marks(index(tile)) != pass) {
        marks(index(tile)) = pass
        nodes(tile) = linksOf(tile)
      }
    }
  }

  private def linksOf(origin: TileCoordinate): Vector[NetworkGraph.Link] =
    NetworkGraph.Directions.filter(direction => step(origin, direction).exists(isNetwork)).map { direction =>
      var previous = origin
      var current = step(origin, direction).head
      var length = 0
      while (current != origin && !isJunction(current)) {
        marks(index(current)) = pass
        val next = connections(current).filter(_ != previous).head
        previous = current
        current = next
        length += 1
      }
      NetworkGraph.Link(
        direction = direction,
        to = current,
        arrival = NetworkGraph.Directions.filter(step(current, _).contains(previous)).head,
        movementClass = if (length == 0) 0 else tiles.classAt(layer, step(origin, direction).head),
        length = length
      )
    }

  private def isJunction(tile: TileCoordinate): Boolean = {
    val connected = connections(tile)
    connected.size != 2 || connected.exists(tiles.classAt(layer, _) != tiles.classAt(layer, tile)) ||
    tiles.hasPassage(layer, tile)
  }

  private def connections(tile: TileCoordinate): Vector[TileCoordinate] =
    neighbours(tile).filter(isNetwork)

  private def neighbours(tile: TileCoordinate): Vector[TileCoordinate] =
    NetworkGraph.Directions.flatMap(step(tile, _))

  private def step(tile: TileCoordinate, direction: Int): Option[TileCoordinate] =
    NetworkGraph.neighbourOf(size = size, tile = tile, direction = direction)

  private def isNetwork(tile: TileCoordinate): Boolean =
    tiles.classAt(layer, tile) != 0

  private def index(tile: TileCoordinate): Int =
    MapStore.indexOf(size, tile)
}

object NetworkGraph {
  val Unlabelled: Int = -1

  val Directions: Vector[Int] = Vector(0, 1, 2, 3)

  private val ColumnSteps: Vector[Int] = Vector(0, 1, 0, -1)
  private val RowSteps: Vector[Int] = Vector(-1, 0, 1, 0)

  def neighbourOf(size: MapSize, tile: TileCoordinate, direction: Int): Option[TileCoordinate] = {
    val x = tile.x + ColumnSteps(direction)
    val y = tile.y + RowSteps(direction)
    Option.when(x >= 0 && x < size.width && y >= 0 && y < size.height)(TileCoordinate(x = x, y = y))
  }

  final case class Link(direction: Int, to: TileCoordinate, arrival: Int, movementClass: Int, length: Int)

  final case class Change(removed: Vector[Int], shifted: Vector[Int])
}
