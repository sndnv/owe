package io.github.sndnv.owe.simulation

import io.github.sndnv.owe.api.core.SpaceId
import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.input.PlayerId
import io.github.sndnv.owe.api.map.MapSize
import io.github.sndnv.owe.api.module.migration.ColumnState
import io.github.sndnv.owe.api.module.migration.EntityTypeState
import io.github.sndnv.owe.api.movement.Goal
import io.github.sndnv.owe.api.movement.Hub
import io.github.sndnv.owe.api.movement.MovementStatus
import io.github.sndnv.owe.api.movement.Roaming

final case class SimulationState(
  tick: Tick,
  seed: Long,
  allocator: SimulationState.Allocator,
  spaces: Vector[SimulationState.Space],
  entityTypes: Vector[EntityTypeState]
)

object SimulationState {
  final case class Allocator(generations: Vector[Int], free: Vector[Int])

  final case class Space(
    space: SpaceId,
    entities: Vector[EntityId],
    wakes: Vector[(EntityId, Tick)],
    notified: Vector[EntityId],
    map: Option[SpaceMap],
    undo: Vector[UndoRecord],
    movement: Option[SpaceMovement]
  )

  final case class SpaceMap(size: MapSize, heights: Vector[Int], layers: Vector[ColumnState], versions: Vector[Long])

  final case class SpaceMovement(layers: Vector[LayerVersions], entries: Vector[MovementEntry], hubs: Vector[Hub])

  final case class LayerVersions(layer: String, versions: Vector[Long])

  final case class MovementEntry(
    entity: EntityId,
    location: Int,
    status: MovementStatus,
    goal: Option[Goal],
    shared: Boolean,
    priority: Int,
    requested: Tick,
    target: EntityId,
    path: Vector[Int],
    versions: Vector[(Int, Long)],
    step: Int,
    progress: Int,
    walks: Int,
    roam: Option[Roam],
    held: Boolean,
    denied: Int
  )

  final case class Roam(remaining: Int, choice: Roaming.JunctionChoice, blocked: Int, extra: Int)

  final case class UndoRecord(
    player: PlayerId,
    sequence: Long,
    tick: Tick,
    price: Long,
    created: Vector[EntityId],
    removed: Vector[EntityTypeState]
  )
}
