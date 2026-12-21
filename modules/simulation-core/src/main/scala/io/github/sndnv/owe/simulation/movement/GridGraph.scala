package io.github.sndnv.owe.simulation.movement

import io.github.sndnv.owe.api.map.MapSize
import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.api.map.TileRectangle
import io.github.sndnv.owe.api.movement.Movement
import io.github.sndnv.owe.simulation.map.MapStore
import it.unimi.dsi.fastutil.ints.IntArrayList

import scala.collection.immutable.SortedMap
import scala.collection.immutable.SortedSet
import scala.collection.mutable

final class GridGraph(size: MapSize, layer: Int, tiles: MovementTiles, registry: MovementRegistry) {
  private val entries: Vector[Array[Option[GridGraph.Entry]]] =
    registry.profiles.map(_ => Array.fill[Option[GridGraph.Entry]](size.chunkCount)(None))

  def stepsFrom(profile: Int, tile: TileCoordinate): Vector[GridGraph.Step] =
    stepsOf(costs = registry.costs(profile)(layer), tile = tile)

  def chunk(profile: Int, chunk: Int): GridGraph.Chunk = {
    val bounds = size.chunkBounds(chunk)
    val versions = (chunk +: neighboursOf(chunk)).map(tiles.versionOf(layer, _))
    entries(profile)(chunk)
      .filter(_.versions == versions)
      .fold {
        val built = build(costs = registry.costs(profile)(layer), bounds = bounds)
        entries(profile)(chunk) = Some(GridGraph.Entry(versions = versions, chunk = built))
        built
      }(_.chunk)
  }

  def costsWithin(profile: Int, origin: TileCoordinate): Array[Long] =
    costsFrom(
      adjacency = adjacencyOf(costs = registry.costs(profile)(layer), bounds = size.chunkBounds(size.chunkIndex(origin))),
      origin = origin
    )

  def costsToward(profile: Int, chunk: Int, seeds: Vector[(TileCoordinate, Long)]): Array[Long] = {
    val adjacency = adjacencyOf(costs = registry.costs(profile)(layer), bounds = size.chunkBounds(chunk))
    val reversed = Array.fill(MapStore.ChunkTiles)(Vector.empty[(Int, Int)])
    adjacency.indices.foreach { from =>
      adjacency(from).foreach { step =>
        reversed(step.to.indexInChunk) = reversed(step.to.indexInChunk) :+ (from -> step.cost)
      }
    }
    val found = Array.fill(MapStore.ChunkTiles)(GridGraph.Unreached)
    val frontier = Frontier()
    def push(index: Int, cost: Long): Unit =
      frontier.push(state = index.toLong, cost = cost, estimate = 0L, parent = Frontier.Empty): Unit
    seeds.foreach((tile, cost) => push(index = tile.indexInChunk, cost = cost))
    var entry = frontier.next(Long.MaxValue)
    while (entry != Frontier.Empty) {
      val index = frontier.stateOf(entry).toInt
      val cost = frontier.costOf(entry)
      found(index) = cost
      reversed(index).foreach((from, price) => push(index = from, cost = cost + price))
      entry = frontier.next(Long.MaxValue)
    }
    found
  }

  def routeThrough(profile: Int, from: TileCoordinate, to: TileCoordinate, chunks: SortedSet[Int]): GridGraph.Route = {
    val costs = registry.costs(profile)(layer)
    val lowest = costs.lowest.toLong
    val frontier = Frontier()
    val positions = IntArrayList()
    def push(tile: TileCoordinate, cost: Long, parent: Int): Unit = {
      val columns = Math.abs(tile.x - to.x).toLong
      val rows = Math.abs(tile.y - to.y).toLong
      val estimate =
        (Math.min(columns, rows) * Movement.Diagonal + Math.abs(columns - rows) * Movement.Straight) * lowest
      if (frontier.push(state = MapStore.indexOf(size, tile).toLong, cost = cost, estimate = estimate, parent = parent)) {
        positions.add(tile.value): Unit
      }
    }
    push(tile = from, cost = 0L, parent = Frontier.Empty)
    var expanded = 0
    var entry = frontier.next(Long.MaxValue)
    while (entry != Frontier.Empty && positions.getInt(entry) != to.value) {
      val cost = frontier.costOf(entry)
      val parent = entry
      expanded += 1
      stepsOf(costs = costs, tile = TileCoordinate.fromValue(positions.getInt(entry)))
        .filter(step => chunks.contains(size.chunkIndex(step.to)))
        .foreach(step => push(tile = step.to, cost = cost + step.cost, parent = parent))
      entry = frontier.next(Long.MaxValue)
    }
    require(
      entry != Frontier.Empty,
      s"Tile [${to.x}, ${to.y}] cannot be reached from [${from.x}, ${from.y}] through chunks [${chunks.mkString(", ")}]"
    )
    GridGraph.Route(
      tiles = frontier.chainTo(entry).tail.map(found => TileCoordinate.fromValue(positions.getInt(found))),
      cost = frontier.costOf(entry),
      expanded = expanded
    )
  }

  private def build(costs: MovementRegistry.Costs, bounds: TileRectangle): GridGraph.Chunk = {
    val transitions = GridGraph.Sides.flatMap(side => transitionsOf(costs = costs, pairs = borderOf(bounds, side)))
    val passages = tilesOf(bounds).filter(tile => tiles.hasPassage(layer, tile) && weightOf(costs, tile) > 0)
    val nodes = (transitions.map(_._1) ++ passages).distinct.sorted
    val positions = SortedMap.from(nodes.zipWithIndex)
    val adjacency = adjacencyOf(costs = costs, bounds = bounds)
    GridGraph.Chunk(
      nodes = nodes,
      crossings = transitions
        .map { (inner, outer) =>
          GridGraph.Crossing(from = positions(inner), to = outer, cost = Movement.Straight * weightOf(costs, outer))
        }
        .sortBy(crossing => (crossing.from, crossing.to.value)),
      edges = nodes.indices.toVector.flatMap { from =>
        val found = costsFrom(adjacency = adjacency, origin = nodes(from))
        nodes.indices.toVector
          .filter(to => to != from && found(nodes(to).indexInChunk) != GridGraph.Unreached)
          .map(to => GridGraph.Edge(from = from, to = to, cost = found(nodes(to).indexInChunk)))
      }
    )
  }

  private def adjacencyOf(costs: MovementRegistry.Costs, bounds: TileRectangle): Array[Vector[GridGraph.Step]] = {
    val adjacency = Array.fill(MapStore.ChunkTiles)(Vector.empty[GridGraph.Step])
    tilesOf(bounds).foreach { tile =>
      adjacency(tile.indexInChunk) = stepsOf(costs = costs, tile = tile).filter(step => bounds.contains(step.to))
    }
    adjacency
  }

  private def transitionsOf(
    costs: MovementRegistry.Costs,
    pairs: Vector[(TileCoordinate, TileCoordinate)]
  ): Vector[(TileCoordinate, TileCoordinate)] = {
    val runs = pairs.indices.foldLeft(Vector.empty[Vector[Int]]) { (found, position) =>
      val (inner, outer) = pairs(position)
      if (!joined(costs = costs, first = inner, second = outer)) {
        found
      } else if (
        found.lastOption.exists(_.last == position - 1) &&
        joined(costs = costs, first = pairs(position - 1)._1, second = inner) &&
        joined(costs = costs, first = pairs(position - 1)._2, second = outer)
      ) {
        found.init :+ (found.last :+ position)
      } else {
        found :+ Vector(position)
      }
    }
    runs
      .flatMap(run => if (run.size < GridGraph.SplitLength) Vector(run((run.size - 1) / 2)) else Vector(run.head, run.last))
      .map(pairs)
  }

  private def costsFrom(adjacency: Array[Vector[GridGraph.Step]], origin: TileCoordinate): Array[Long] = {
    val found = Array.fill(MapStore.ChunkTiles)(GridGraph.Unreached)
    val pending = mutable.PriorityQueue.empty[Long](using Ordering.Long.reverse)
    found(origin.indexInChunk) = 0L
    pending.enqueue(origin.indexInChunk.toLong)
    while (pending.nonEmpty) {
      val key = pending.dequeue()
      val cost = key / MapStore.ChunkTiles
      adjacency((key % MapStore.ChunkTiles).toInt).foreach { step =>
        val next = cost + step.cost
        if (next < found(step.to.indexInChunk)) {
          found(step.to.indexInChunk) = next
          pending.enqueue(next * MapStore.ChunkTiles + step.to.indexInChunk)
        }
      }
    }
    found
  }

  private def stepsOf(costs: MovementRegistry.Costs, tile: TileCoordinate): Vector[GridGraph.Step] =
    GridGraph.Directions.flatMap { direction =>
      offset(tile, direction).filter(to => tiles.isStep(layer = layer, costs = costs, from = tile, to = to)).map { to =>
        GridGraph.Step(
          direction = direction,
          to = to,
          cost = (if (direction % 2 == 0) Movement.Straight else Movement.Diagonal) * weightOf(costs, to)
        )
      }
    }

  private def joined(costs: MovementRegistry.Costs, first: TileCoordinate, second: TileCoordinate): Boolean =
    canStep(costs = costs, from = first, to = second) && canStep(costs = costs, from = second, to = first)

  private def canStep(costs: MovementRegistry.Costs, from: TileCoordinate, to: TileCoordinate): Boolean =
    tiles.canStep(layer = layer, costs = costs, from = from, to = to)

  private def weightOf(costs: MovementRegistry.Costs, tile: TileCoordinate): Int =
    tiles.weightAt(layer = layer, costs = costs, tile = tile)

  private def borderOf(bounds: TileRectangle, side: Int): Vector[(TileCoordinate, TileCoordinate)] =
    tilesOf(bounds).flatMap(inner => offset(inner, side).filterNot(bounds.contains).map(inner -> _))

  private def tilesOf(bounds: TileRectangle): Vector[TileCoordinate] =
    (for {
      y <- bounds.origin.y until bounds.origin.y + bounds.height
      x <- bounds.origin.x until bounds.origin.x + bounds.width
    } yield TileCoordinate(x = x, y = y)).toVector

  def neighboursOf(chunk: Int): Vector[Int] = {
    val column = chunk % size.chunkColumns
    val row = chunk / size.chunkColumns
    Vector(
      Option.when(row > 0)(chunk - size.chunkColumns),
      Option.when(column + 1 < size.chunkColumns)(chunk + 1),
      Option.when(row + 1 < size.chunkRows)(chunk + size.chunkColumns),
      Option.when(column > 0)(chunk - 1)
    ).flatten
  }

  private def offset(tile: TileCoordinate, direction: Int): Option[TileCoordinate] =
    Option.when(GridGraph.isInside(size = size, tile = tile, direction = direction))(
      GridGraph.stepTo(tile = tile, direction = direction)
    )
}

object GridGraph {
  val Directions: Vector[Int] = Vector(0, 1, 2, 3, 4, 5, 6, 7)

  val SplitLength: Int = 6
  val Unreached: Long = Long.MaxValue

  private val Sides: Vector[Int] = Directions.filter(_ % 2 == 0)
  private val ColumnSteps: Vector[Int] = Vector(0, 1, 1, 1, 0, -1, -1, -1)
  private val RowSteps: Vector[Int] = Vector(-1, -1, 0, 1, 1, 1, 0, -1)

  private[movement] def stepTo(tile: TileCoordinate, direction: Int): TileCoordinate =
    TileCoordinate(x = tile.x + ColumnSteps(direction), y = tile.y + RowSteps(direction))

  private def isInside(size: MapSize, tile: TileCoordinate, direction: Int): Boolean = {
    val x = tile.x + ColumnSteps(direction)
    val y = tile.y + RowSteps(direction)
    x >= 0 && x < size.width && y >= 0 && y < size.height
  }

  final case class Step(direction: Int, to: TileCoordinate, cost: Int)

  final case class Crossing(from: Int, to: TileCoordinate, cost: Int)

  final case class Edge(from: Int, to: Int, cost: Long)

  final case class Chunk(nodes: Vector[TileCoordinate], crossings: Vector[Crossing], edges: Vector[Edge])

  final case class Route(tiles: Vector[TileCoordinate], cost: Long, expanded: Int)

  final case class Entry(versions: Vector[Long], chunk: Chunk)
}
