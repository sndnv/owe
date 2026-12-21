package io.github.sndnv.owe.simulation.movement

import io.github.sndnv.owe.api.map.MapSize
import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.api.movement.Movement
import it.unimi.dsi.fastutil.ints.Int2LongRBTreeMap
import it.unimi.dsi.fastutil.ints.IntArrayList
import it.unimi.dsi.fastutil.ints.IntRBTreeSet

import java.util.BitSet
import scala.collection.Searching
import scala.collection.mutable

final class FlowField(
  size: MapSize,
  grid: GridGraph,
  tiles: MovementTiles,
  layer: Int,
  profile: Int,
  costs: MovementRegistry.Costs,
  goal: TileCoordinate
) {
  private val frontier: Frontier = Frontier()
  private val settled: Int2LongRBTreeMap = Int2LongRBTreeMap()
  private val areas: mutable.TreeMap[Int, FlowField.Area] = mutable.TreeMap.empty
  private val depends: BitSet = BitSet()
  private val isolated: IntRBTreeSet = IntRBTreeSet()
  private var bound: Long = 0L
  private var chosen: Int = 0

  private lazy val towardGoal: Array[Long] =
    grid.costsToward(profile = profile, chunk = size.chunkIndex(goal), seeds = Vector(goal -> 0L))

  settled.defaultReturnValue(GridGraph.Unreached)
  push(tile = goal, cost = 0L)

  def next(tile: TileCoordinate): FlowField.Next =
    if (tile == goal) FlowField.Next.Arrived
    else if (tiles.weightAt(layer = layer, costs = costs, tile = tile) == 0)
      grid
        .stepsFrom(profile = profile, tile = tile)
        .flatMap { step =>
          areaOf(step.to)
            .map(_.values(step.to.indexInChunk))
            .filter(_ != GridGraph.Unreached)
            .map(value => (step.cost + value, step.to))
        }
        .minByOption(_._1)
        .fold(FlowField.Next.Unreachable)((_, toward) => FlowField.Next.Toward(toward))
    else
      areaOf(tile).filter(_.values(tile.indexInChunk) != GridGraph.Unreached).fold(FlowField.Next.Unreachable) { area =>
        if (area.directions(tile.indexInChunk) == FlowField.Unknown)
          area.directions(tile.indexInChunk) = directionOf(tile = tile, area = area)
        FlowField.Next.Toward(GridGraph.stepTo(tile = tile, direction = area.directions(tile.indexInChunk)))
      }

  def dependsOn(chunk: Int): Boolean =
    depends.get(chunk)

  def chunks: Vector[(Int, Long)] =
    areas.toVector.map((chunk, area) => chunk -> area.bound)

  def reached: Int =
    settled.size

  private[movement] def computed: Int =
    chosen

  private def directionOf(tile: TileCoordinate, area: FlowField.Area): Byte = {
    chosen += 1
    val chunk = size.chunkIndex(tile)
    val data = chunkOf(chunk)
    val outward = data.crossings.collect { case crossing if data.nodes(crossing.from) == tile => crossing.to }
    val (_, direction) = grid
      .stepsFrom(profile = profile, tile = tile)
      .flatMap { step =>
        val rest =
          if (size.chunkIndex(step.to) == chunk) Some(area.values(step.to.indexInChunk))
          else Option.when(outward.contains(step.to))(settled.get(step.to.value))
        rest.filter(_ != GridGraph.Unreached).map(value => (step.cost + value, step.direction))
      }
      .minBy(_._1)
    direction.toByte
  }

  private def areaOf(tile: TileCoordinate): Option[FlowField.Area] = {
    val chunk = size.chunkIndex(tile)
    areas.get(chunk).filter(area => area.values(tile.indexInChunk) <= area.bound).orElse {
      if (isolated.contains(tile.value) || !advanceFor(tile)) {
        isolated.add(tile.value): Unit
        None
      } else {
        val values = grid.costsToward(profile = profile, chunk = chunk, seeds = seedsIn(chunk))
        val area = FlowField.Area(values = values, bound = bound, directions = Array.fill(values.length)(FlowField.Unknown))
        areas(chunk) = area
        Some(area)
      }
    }
  }

  private def advanceFor(tile: TileCoordinate): Boolean = {
    val chunk = size.chunkIndex(tile)
    val within = grid.costsWithin(profile = profile, origin = tile)
    def best: Long =
      seedsIn(chunk)
        .collect { case (seed, value) if within(seed.indexInChunk) != GridGraph.Unreached => value + within(seed.indexInChunk) }
        .minOption
        .getOrElse(GridGraph.Unreached)
    val pending = IntArrayList()
    val seen = IntRBTreeSet()
    pending.add(tile.value)
    seen.add(tile.value)
    var reaches = false
    var current = best
    while (current > bound && (reaches || !pending.isEmpty)) {
      if (current != GridGraph.Unreached) advanceTo(current)
      else {
        reaches = reaches || probe(pending = pending, seen = seen)
        if (reaches || !pending.isEmpty) advanceOne()
      }
      current = best
    }
    current <= bound
  }

  private def probe(pending: IntArrayList, seen: IntRBTreeSet): Boolean = {
    val tile = TileCoordinate.fromValue(pending.removeInt(pending.size - 1))
    val chunk = size.chunkIndex(tile)
    val data = chunkOf(chunk)
    val ahead = data.nodes.search(tile) match {
      case Searching.Found(node) =>
        data.edges.filter(_.from == node).map(edge => data.nodes(edge.to)) ++
          data.crossings.filter(_.from == node).map(_.to)
      case _ =>
        val within = grid.costsWithin(profile = profile, origin = tile)
        data.nodes.filter(node => within(node.indexInChunk) != GridGraph.Unreached)
    }
    ahead.foreach(next => if (seen.add(next.value)) pending.add(next.value): Unit)
    chunk == size.chunkIndex(goal) && towardGoal(tile.indexInChunk) != GridGraph.Unreached
  }

  private def advanceTo(limit: Long): Unit = {
    var entry = frontier.next(limit)
    while (entry != Frontier.Empty) {
      settle(entry)
      entry = frontier.next(limit)
    }
    bound = limit
  }

  private def advanceOne(): Unit = {
    val entry = frontier.next(Long.MaxValue)
    if (entry == Frontier.Empty) bound = Long.MaxValue
    else {
      settle(entry)
      bound = frontier.costOf(entry)
    }
  }

  private def settle(entry: Int): Unit = {
    val tile = TileCoordinate.fromValue(frontier.stateOf(entry).toInt)
    val cost = frontier.costOf(entry)
    val chunk = size.chunkIndex(tile)
    val data = chunkOf(chunk)
    settled.put(tile.value, cost): Unit
    data.nodes.search(tile) match {
      case Searching.Found(node) =>
        data.edges.filter(_.to == node).foreach(edge => push(tile = data.nodes(edge.from), cost = cost + edge.cost))
        data.crossings.filter(_.from == node).foreach { crossing =>
          push(tile = crossing.to, cost = cost + Movement.Straight * tiles.weightAt(layer = layer, costs = costs, tile = tile))
        }
      case _ =>
        val toward = grid.costsToward(profile = profile, chunk = chunk, seeds = Vector(tile -> cost))
        data.nodes
          .filter(node => toward(node.indexInChunk) != GridGraph.Unreached)
          .foreach(node => push(tile = node, cost = toward(node.indexInChunk)))
    }
  }

  private def seedsIn(chunk: Int): Vector[(TileCoordinate, Long)] =
    (chunkOf(chunk).nodes ++ Vector(goal).filter(size.chunkIndex(_) == chunk))
      .filter(seed => settled.containsKey(seed.value))
      .map(seed => seed -> settled.get(seed.value))

  private def chunkOf(chunk: Int): GridGraph.Chunk = {
    depends.set(chunk)
    grid.neighboursOf(chunk).foreach(depends.set)
    grid.chunk(profile = profile, chunk = chunk)
  }

  private def push(tile: TileCoordinate, cost: Long): Unit =
    frontier.push(state = tile.value.toLong, cost = cost, estimate = 0L, parent = Frontier.Empty): Unit
}

object FlowField {
  enum Next {
    case Arrived
    case Toward(tile: TileCoordinate)
    case Unreachable
  }

  final case class Area(values: Array[Long], bound: Long, directions: Array[Byte])

  private val Unknown: Byte = -1
}
