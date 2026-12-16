package io.github.sndnv.owe.simulation.movement

import io.github.sndnv.owe.api.map.MapSize
import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.api.movement.Movement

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
  private val settled: mutable.TreeMap[Int, Long] = mutable.TreeMap.empty
  private val areas: mutable.TreeMap[Int, FlowField.Area] = mutable.TreeMap.empty
  private val depends: mutable.TreeSet[Int] = mutable.TreeSet.empty
  private var bound: Long = 0L

  push(tile = goal, cost = 0L)

  def next(tile: TileCoordinate): FlowField.Next =
    if (tile == goal) FlowField.Next.Arrived
    else if (tiles.weightAt(layer = layer, costs = costs, tile = tile) == 0)
      grid
        .stepsFrom(profile = profile, tile = tile)
        .flatMap { step =>
          Option(areaOf(step.to).values(step.to.indexInChunk))
            .filter(_ != GridGraph.Unreached)
            .map(value => (step.cost + value, step.to))
        }
        .minByOption(_._1)
        .fold(FlowField.Next.Unreachable)((_, toward) => FlowField.Next.Toward(toward))
    else {
      val chunk = size.chunkIndex(tile)
      val area = areaOf(tile)
      if (area.values(tile.indexInChunk) == GridGraph.Unreached) FlowField.Next.Unreachable
      else {
        val data = chunkOf(chunk)
        val outward = data.crossings.collect { case crossing if data.nodes(crossing.from) == tile => crossing.to }
        val (_, toward) = grid
          .stepsFrom(profile = profile, tile = tile)
          .flatMap { step =>
            val rest =
              if (size.chunkIndex(step.to) == chunk) Some(area.values(step.to.indexInChunk))
              else settled.get(step.to.value).filter(_ => outward.contains(step.to))
            rest.filter(_ != GridGraph.Unreached).map(value => (step.cost + value, step.to))
          }
          .minBy(_._1)
        FlowField.Next.Toward(toward)
      }
    }

  def dependsOn(chunk: Int): Boolean =
    depends.contains(chunk)

  def chunks: Vector[(Int, Long)] =
    areas.toVector.map((chunk, area) => chunk -> area.bound)

  def reached: Int =
    settled.size

  private def areaOf(tile: TileCoordinate): FlowField.Area = {
    val chunk = size.chunkIndex(tile)
    areas.get(chunk).filter(area => area.values(tile.indexInChunk) <= area.bound).getOrElse {
      advanceFor(tile)
      val area = FlowField.Area(
        values = grid.costsToward(profile = profile, chunk = chunk, seeds = seedsIn(chunk)),
        bound = bound
      )
      areas(chunk) = area
      area
    }
  }

  private def advanceFor(tile: TileCoordinate): Unit = {
    val chunk = size.chunkIndex(tile)
    val within = grid.costsWithin(profile = profile, origin = tile)
    def best: Long =
      seedsIn(chunk)
        .collect { case (seed, value) if within(seed.indexInChunk) != GridGraph.Unreached => value + within(seed.indexInChunk) }
        .minOption
        .getOrElse(GridGraph.Unreached)
    var current = best
    while (current > bound) {
      if (current == GridGraph.Unreached) advanceOne() else advanceTo(current)
      current = best
    }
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
    settled(tile.value) = cost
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
      .flatMap(seed => settled.get(seed.value).map(seed -> _))

  private def chunkOf(chunk: Int): GridGraph.Chunk = {
    depends += chunk
    depends ++= grid.neighboursOf(chunk)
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

  final case class Area(values: Array[Long], bound: Long)
}
