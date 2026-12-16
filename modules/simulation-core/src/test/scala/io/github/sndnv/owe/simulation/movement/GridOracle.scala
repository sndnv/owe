package io.github.sndnv.owe.simulation.movement

import io.github.sndnv.owe.api.map.MapSize
import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.simulation.map.MapContent

import scala.collection.mutable

final class GridOracle(
  size: MapSize,
  classOf: TileCoordinate => Int,
  heightOf: TileCoordinate => Int,
  passageAt: TileCoordinate => Boolean,
  costs: MovementRegistry.Costs
) {
  def stepsFrom(from: TileCoordinate): Vector[GridGraph.Step] =
    GridOracle.Offsets.zipWithIndex.flatMap { case ((columns, rows), direction) =>
      val x = from.x + columns
      val y = from.y + rows
      if (x < 0 || x >= size.width || y < 0 || y >= size.height) {
        None
      } else {
        val to = TileCoordinate(x = x, y = y)
        val corners =
          if (columns != 0 && rows != 0) Vector(TileCoordinate(x = x, y = from.y), TileCoordinate(x = from.x, y = y))
          else Vector.empty
        Option.when(allowed(from, to) && corners.forall(corner => allowed(from, corner) && allowed(corner, to))) {
          GridGraph.Step(direction = direction, to = to, cost = (if (corners.isEmpty) 256 else 362) * costs.weights(classOf(to)))
        }
      }
    }

  def distancesFrom(origin: TileCoordinate, inside: TileCoordinate => Boolean): Vector[Long] = {
    val distances = Array.fill(size.width * size.height)(Long.MaxValue)
    def index(tile: TileCoordinate): Int = tile.y * size.width + tile.x
    val pending = mutable.Queue(origin)
    distances(index(origin)) = 0L
    while (pending.nonEmpty) {
      val tile = pending.dequeue()
      stepsFrom(tile).filter(step => inside(step.to)).foreach { step =>
        val next = distances(index(tile)) + step.cost
        if (next < distances(index(step.to))) {
          distances(index(step.to)) = next
          pending.enqueue(step.to)
        }
      }
    }
    distances.toVector
  }

  def costsToward(seeds: Vector[(TileCoordinate, Long)], inside: TileCoordinate => Boolean): Vector[Long] =
    reversed(seeds = seeds, moves = from => if (inside(from)) stepsFrom(from).filter(step => inside(step.to)) else Vector.empty)

  def movesFrom(from: TileCoordinate): Vector[GridGraph.Step] = {
    val chunk = size.chunkIndex(from)
    lazy val crossings = transitionsIn(chunk)
    stepsFrom(from).filter(step => size.chunkIndex(step.to) == chunk || crossings.contains((from, step.to)))
  }

  def distancesToward(goal: TileCoordinate): Vector[Long] =
    reversed(seeds = Vector(goal -> 0L), moves = movesFrom)

  def transitionsIn(chunk: Int): Vector[(TileCoordinate, TileCoordinate)] = {
    val left = (chunk % size.chunkColumns) * MapSize.ChunkSize
    val top = (chunk / size.chunkColumns) * MapSize.ChunkSize
    val right = Math.min(left + MapSize.ChunkSize, size.width) - 1
    val bottom = Math.min(top + MapSize.ChunkSize, size.height) - 1
    val borders = Vector(
      Option.when(top > 0)(
        (left to right).toVector.map(x => (TileCoordinate(x = x, y = top), TileCoordinate(x = x, y = top - 1)))
      ),
      Option.when(right < size.width - 1)(
        (top to bottom).toVector.map(y => (TileCoordinate(x = right, y = y), TileCoordinate(x = right + 1, y = y)))
      ),
      Option.when(bottom < size.height - 1)(
        (left to right).toVector.map(x => (TileCoordinate(x = x, y = bottom), TileCoordinate(x = x, y = bottom + 1)))
      ),
      Option.when(left > 0)(
        (top to bottom).toVector.map(y => (TileCoordinate(x = left, y = y), TileCoordinate(x = left - 1, y = y)))
      )
    ).flatten
    borders.flatMap(runsOf).flatMap { run =>
      if (run.size >= 6) Vector(run.head, run.last) else Vector(run((run.size - 1) / 2))
    }
  }

  def chunk(chunk: Int): GridGraph.Chunk = {
    val left = (chunk % size.chunkColumns) * MapSize.ChunkSize
    val top = (chunk / size.chunkColumns) * MapSize.ChunkSize
    val right = Math.min(left + MapSize.ChunkSize, size.width) - 1
    val bottom = Math.min(top + MapSize.ChunkSize, size.height) - 1
    val area = for {
      y <- top to bottom
      x <- left to right
    } yield TileCoordinate(x = x, y = y)
    val transitions = transitionsIn(chunk)
    val nodes =
      (transitions.map(_._1) ++ area.filter(tile => passageAt(tile) && costs.weights(classOf(tile)) > 0)).distinct.sortBy(_.value)
    def local(tile: TileCoordinate): Int = (tile.y - top) * (right - left + 1) + tile.x - left
    val adjacency = area.toVector.map { tile =>
      stepsFrom(tile).filter(step => step.to.x >= left && step.to.x <= right && step.to.y >= top && step.to.y <= bottom)
    }
    GridGraph.Chunk(
      nodes = nodes,
      crossings = transitions
        .map { (inner, outer) =>
          GridGraph.Crossing(from = nodes.indexOf(inner), to = outer, cost = 256 * costs.weights(classOf(outer)))
        }
        .sortBy(crossing => (crossing.from, crossing.to.value)),
      edges = nodes.indices.toVector.flatMap { from =>
        val distances = Array.fill(area.size)(Long.MaxValue)
        val pending = mutable.Queue(nodes(from))
        distances(local(nodes(from))) = 0L
        while (pending.nonEmpty) {
          val tile = pending.dequeue()
          adjacency(local(tile)).foreach { step =>
            val next = distances(local(tile)) + step.cost
            if (next < distances(local(step.to))) {
              distances(local(step.to)) = next
              pending.enqueue(step.to)
            }
          }
        }
        nodes.indices.toVector
          .filter(to => to != from && distances(local(nodes(to))) != Long.MaxValue)
          .map(to => GridGraph.Edge(from = from, to = to, cost = distances(local(nodes(to)))))
      }
    )
  }

  private def reversed(
    seeds: Vector[(TileCoordinate, Long)],
    moves: TileCoordinate => Vector[GridGraph.Step]
  ): Vector[Long] = {
    val distances = Array.fill(size.width * size.height)(Long.MaxValue)
    def index(tile: TileCoordinate): Int = tile.y * size.width + tile.x
    val incoming = Array.fill(size.width * size.height)(Vector.empty[(TileCoordinate, Long)])
    MapContent.rowMajor(size).foreach { from =>
      moves(from).foreach(step => incoming(index(step.to)) = incoming(index(step.to)) :+ (from -> step.cost.toLong))
    }
    val pending = mutable.Queue.empty[TileCoordinate]
    seeds.foreach { (seed, cost) =>
      if (cost < distances(index(seed))) {
        distances(index(seed)) = cost
        pending.enqueue(seed)
      }
    }
    while (pending.nonEmpty) {
      val tile = pending.dequeue()
      incoming(index(tile)).foreach { (from, cost) =>
        val next = distances(index(tile)) + cost
        if (next < distances(index(from))) {
          distances(index(from)) = next
          pending.enqueue(from)
        }
      }
    }
    distances.toVector
  }

  private def runsOf(pairs: Vector[(TileCoordinate, TileCoordinate)]): Vector[Vector[(TileCoordinate, TileCoordinate)]] = {
    val runs = mutable.ArrayBuffer.empty[Vector[(TileCoordinate, TileCoordinate)]]
    var current = Vector.empty[(TileCoordinate, TileCoordinate)]
    pairs.foreach { (inner, outer) =>
      val open = both(inner, outer)
      if (
        open && current.lastOption
          .exists((previousInner, previousOuter) => both(previousInner, inner) && both(previousOuter, outer))
      ) {
        current = current :+ (inner, outer)
      } else {
        if (current.nonEmpty) runs += current
        current = if (open) Vector((inner, outer)) else Vector.empty
      }
    }
    if (current.nonEmpty) runs += current
    runs.toVector
  }

  def isEnterable(tile: TileCoordinate): Boolean =
    costs.weights(classOf(tile)) > 0

  private def both(first: TileCoordinate, second: TileCoordinate): Boolean =
    allowed(first, second) && allowed(second, first)

  private def allowed(from: TileCoordinate, to: TileCoordinate): Boolean =
    isEnterable(to) &&
      ((BigInt(heightOf(from)) - heightOf(to)).abs <= costs.maxStep || costs.ramps(classOf(from)) || costs.ramps(classOf(to)))
}

object GridOracle {
  private val Offsets: Vector[(Int, Int)] = Vector((0, -1), (1, -1), (1, 0), (1, 1), (0, 1), (-1, 1), (-1, 0), (-1, -1))
}
