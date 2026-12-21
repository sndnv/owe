package io.github.sndnv.owe.simulation.movement

import io.github.sndnv.owe.api.map.MapSize
import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.simulation.map.MapContent
import io.github.sndnv.owe.simulation.map.MapStore
import it.unimi.dsi.fastutil.ints.IntArrayFIFOQueue
import it.unimi.dsi.fastutil.ints.IntArrayList

import java.util.Arrays
import java.util.BitSet
import scala.collection.mutable

final class NetworkGraph(size: MapSize, layer: Int, tiles: MovementTiles) {
  private val labels: Array[Int] = Array.fill(size.chunkCount * MapStore.ChunkTiles)(NetworkGraph.Unlabelled)
  private val marks: Array[Int] = new Array[Int](size.chunkCount * MapStore.ChunkTiles)
  private val owners: Array[Int] = new Array[Int](size.chunkCount * MapStore.ChunkTiles)
  private val nodes: mutable.TreeMap[TileCoordinate, Vector[NetworkGraph.Link]] = mutable.TreeMap.empty
  private val placed: BitSet = BitSet()
  private val edited: BitSet = BitSet()
  private var pass: Int = 0
  private var keys: Array[Int] = Array.empty
  private var seen: Int = 0

  def visited: Int = seen

  def keyAt(tile: TileCoordinate): Int =
    labels(index(tile))

  def rankOf(key: Int): Int =
    Math.max(0, Arrays.binarySearch(keys, key) + 1)

  def networkAt(tile: TileCoordinate): Int =
    rankOf(keyAt(tile))

  def rebuild(changed: Vector[TileCoordinate]): NetworkGraph.Change = {
    seen = 0
    val before = keys
    val seeds = (changed ++ changed.flatMap(neighbours)).distinct.sorted
    val touched = seeds.map(keyAt).filter(_ != NetworkGraph.Unlabelled).distinct.sorted
    val moved = mutable.TreeSet.empty[Int]
    changed.foreach(tile => edited.set(index(tile)))
    val created = label(seeds = seeds, moved = moved)
    changed.foreach { tile =>
      edited.clear(index(tile))
      if (!isNetwork(tile)) labels(index(tile)) = NetworkGraph.Unlabelled
    }
    relink(seeds)
    val kept = before.filterNot(key => touched.contains(key))
    keys = (kept ++ created).sorted
    val relabelled = touched.filter(key => moved.contains(key) || !created.contains(key))
    NetworkGraph.Change(
      touched = touched,
      shifted = before.toVector.filter(key =>
        !relabelled.contains(key) && Arrays.binarySearch(before, key) != Arrays.binarySearch(keys, key)
      ),
      relabelled = relabelled
    )
  }

  def directionsFrom(tile: TileCoordinate): Vector[Int] =
    NetworkGraph.Directions.filter(direction => step(tile, direction).exists(isNetwork))

  def stretch(origin: TileCoordinate, direction: Int): Vector[TileCoordinate] = {
    val found = Vector.newBuilder[TileCoordinate]
    val end = follow(origin = origin, direction = direction, stops = tile => placed.get(index(tile))) { tile =>
      found.addOne(tile): Unit
    }
    found.addOne(end).result()
  }

  def networks: Vector[Int] =
    MapContent.rowMajor(size).map(networkAt)

  def junctions: Vector[(TileCoordinate, Vector[NetworkGraph.Link])] =
    nodes.toVector

  private def label(seeds: Vector[TileCoordinate], moved: mutable.TreeSet[Int]): Vector[Int] = {
    pass += 1
    val parents = IntArrayList()
    val lows = IntArrayList()
    val found = IntArrayList()
    def rootOf(element: Int): Int = {
      var current = element
      while (parents.getInt(current) != current) {
        parents.set(current, parents.getInt(parents.getInt(current))): Unit
        current = parents.getInt(current)
      }
      current
    }
    def join(first: Int, second: Int): Unit = {
      val one = rootOf(first)
      val other = rootOf(second)
      val low = Math.min(lows.getInt(one), lows.getInt(other))
      parents.set(Math.max(one, other), Math.min(one, other)): Unit
      lows.set(one, low): Unit
      lows.set(other, low): Unit
    }
    def visit(tile: TileCoordinate, element: Int): Unit = {
      seen += 1
      marks(index(tile)) = pass
      owners(index(tile)) = element
      found.add(tile.value): Unit
    }
    def expand(search: NetworkGraph.Search): Unit = {
      val tile = TileCoordinate.fromValue(search.queue.dequeueInt())
      NetworkGraph.Directions.foreach { direction =>
        if (NetworkGraph.isInside(size = size, tile = tile, direction = direction)) {
          val next = NetworkGraph.stepTo(tile = tile, direction = direction)
          if (isNetwork(next)) {
            if (marks(index(next)) == pass) join(search.element, owners(index(next)))
            else {
              visit(tile = next, element = search.element)
              val root = rootOf(search.element)
              lows.set(root, Math.min(lows.getInt(root), next.value)): Unit
              search.queue.enqueue(next.value)
            }
          }
        }
      }
    }
    def settles(active: Vector[NetworkGraph.Search]): Boolean =
      active.isEmpty || {
        val root = rootOf(active.head.element)
        val key = active.head.label
        val first = TileCoordinate.fromValue(key)
        active.forall(search => search.label == key && rootOf(search.element) == root) && lows.getInt(root) >= key &&
        isNetwork(first) && (marks(index(first)) != pass || rootOf(owners(index(first))) == root)
      }

    val searches = seeds.filter(isNetwork).flatMap { seed =>
      val element = parents.size
      parents.add(element)
      lows.add(seed.value)
      visit(tile = seed, element = element)
      Option.when(!edited.get(index(seed))) {
        val search = NetworkGraph.Search(element = element, label = labels(index(seed)), queue = IntArrayFIFOQueue())
        search.queue.enqueue(seed.value)
        search
      }
    }
    seeds.filter(tile => edited.get(index(tile)) && isNetwork(tile)).foreach { tile =>
      neighbours(tile).filter(isNetwork).foreach(next => join(owners(index(tile)), owners(index(next))))
    }
    var active = searches
    while (!settles(active)) {
      active.foreach(expand)
      active = active.filter(!_.queue.isEmpty)
    }
    val held = active.headOption.map(search => (rootOf(search.element), search.label))
    def keyOf(element: Int): Int = {
      val root = rootOf(element)
      held.filter(_._1 == root).fold(lows.getInt(root))(_._2)
    }
    (0 until found.size).foreach { position =>
      val tile = TileCoordinate.fromValue(found.getInt(position))
      val key = keyOf(owners(index(tile)))
      if (!edited.get(index(tile)) && labels(index(tile)) != key) moved += labels(index(tile))
      labels(index(tile)) = key
    }
    (0 until parents.size).map(keyOf).distinct.sorted.toVector
  }

  private def relink(seeds: Vector[TileCoordinate]): Unit = {
    pass += 1
    val linked = mutable.TreeSet.empty[TileCoordinate]
    def link(tile: TileCoordinate): Unit =
      if (linked.add(tile)) place(tile)
    seeds.foreach(unplace)
    val junctions = seeds.filter(tile => isNetwork(tile) && isJunction(tile))
    junctions.foreach(link)
    junctions.foreach(junction => nodes(junction).foreach(found => link(found.to)))
    seeds.foreach { tile =>
      if (isNetwork(tile) && !linked.contains(tile) && marks(index(tile)) != pass) {
        val ends = directionsFrom(tile).map(direction => walk(origin = tile, direction = direction))
        if (ends.head._1 == tile) link(ends.head._2)
        else ends.foreach(end => link(end._1))
      }
    }
  }

  private def walk(origin: TileCoordinate, direction: Int): (TileCoordinate, TileCoordinate) = {
    var first = origin.value
    val end = follow(origin = origin, direction = direction, stops = isJunction) { tile =>
      seen += 1
      marks(index(tile)) = pass
      first = Math.min(first, tile.value)
    }
    (end, TileCoordinate.fromValue(first))
  }

  private def follow(origin: TileCoordinate, direction: Int, stops: TileCoordinate => Boolean)(
    visit: TileCoordinate => Unit
  ): TileCoordinate = {
    var previous = origin
    var current = NetworkGraph.stepTo(tile = origin, direction = direction)
    while (current != origin && !stops(current)) {
      visit(current)
      var onward = 0
      while (!leads(tile = current, direction = onward, previous = previous)) onward += 1
      previous = current
      current = NetworkGraph.stepTo(tile = previous, direction = onward)
    }
    current
  }

  private def place(tile: TileCoordinate): Unit = {
    nodes(tile) = linksOf(tile)
    placed.set(index(tile))
  }

  private def unplace(tile: TileCoordinate): Unit = {
    nodes -= tile
    placed.clear(index(tile))
  }

  private def leads(tile: TileCoordinate, direction: Int, previous: TileCoordinate): Boolean =
    NetworkGraph.isInside(size = size, tile = tile, direction = direction) && {
      val next = NetworkGraph.stepTo(tile = tile, direction = direction)
      next != previous && isNetwork(next)
    }

  private def linksOf(origin: TileCoordinate): Vector[NetworkGraph.Link] =
    directionsFrom(origin).map { direction =>
      var previous = origin
      var length = 0
      val end = follow(origin = origin, direction = direction, stops = isJunction) { tile =>
        seen += 1
        unplace(tile)
        previous = tile
        length += 1
      }
      NetworkGraph.Link(
        direction = direction,
        to = end,
        arrival = NetworkGraph.Directions.filter(step(end, _).contains(previous)).head,
        movementClass = if (length == 0) 0 else tiles.classAt(layer, NetworkGraph.stepTo(tile = origin, direction = direction)),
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

  def neighbourOf(size: MapSize, tile: TileCoordinate, direction: Int): Option[TileCoordinate] =
    Option.when(isInside(size = size, tile = tile, direction = direction))(stepTo(tile = tile, direction = direction))

  private[simulation] def isInside(size: MapSize, tile: TileCoordinate, direction: Int): Boolean = {
    val x = tile.x + ColumnSteps(direction)
    val y = tile.y + RowSteps(direction)
    x >= 0 && x < size.width && y >= 0 && y < size.height
  }

  private[simulation] def stepTo(tile: TileCoordinate, direction: Int): TileCoordinate =
    TileCoordinate(x = tile.x + ColumnSteps(direction), y = tile.y + RowSteps(direction))

  final case class Link(direction: Int, to: TileCoordinate, arrival: Int, movementClass: Int, length: Int)

  final case class Change(touched: Vector[Int], shifted: Vector[Int], relabelled: Vector[Int])

  private final case class Search(element: Int, label: Int, queue: IntArrayFIFOQueue)
}
