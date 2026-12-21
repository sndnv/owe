package io.github.sndnv.owe.simulation.map

import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.api.map.TileOffset
import io.github.sndnv.owe.api.placement.Candidate

import scala.collection.immutable.SortedSet

final class PlannedPlacements private (
  val candidates: Vector[Candidate],
  footprints: Vector[Vector[(Int, Int)]],
  positions: SortedSet[(Int, Int)]
) {
  def contains(position: (Int, Int)): Boolean =
    positions.contains(position)

  def near(types: Vector[String], distance: Int, around: Vector[(Int, Int)]): Boolean =
    candidates.lazyZip(footprints).exists { (candidate, footprint) =>
      types.contains(candidate.entityType.name) && footprint.exists { position =>
        around.exists(PlannedPlacements.chebyshev(position, _) <= distance)
      }
    }

  def added(candidate: Candidate): PlannedPlacements = {
    val footprint = PlannedPlacements.positionsOf(candidate)
    new PlannedPlacements(
      candidates = candidates :+ candidate,
      footprints = footprints :+ footprint,
      positions = positions ++ footprint
    )
  }
}

object PlannedPlacements {
  val Empty: PlannedPlacements =
    new PlannedPlacements(candidates = Vector.empty, footprints = Vector.empty, positions = SortedSet.empty)

  def chebyshev(first: (Int, Int), second: (Int, Int)): Int =
    Math.max(Math.abs(first._1 - second._1), Math.abs(first._2 - second._2))

  def positionsOf(candidate: Candidate): Vector[(Int, Int)] =
    candidate.entityType.placement.toVector.flatMap { placement =>
      positionsAt(candidate.origin, placement.oriented(candidate.variant, candidate.orientation).footprint.offsets)
    }

  def positionsAt(origin: TileCoordinate, offsets: Vector[TileOffset]): Vector[(Int, Int)] =
    offsets.map(offset => (origin.x + offset.dx, origin.y + offset.dy))
}
