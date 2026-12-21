package io.github.sndnv.owe.simulation

import io.github.sndnv.owe.api.core.FactionId
import io.github.sndnv.owe.api.core.SpaceId
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.api.movement.NetworkId
import io.github.sndnv.owe.simulation.movement.NetworkGraph

final case class SimulationCaches(spaces: Vector[SimulationCaches.Space])

object SimulationCaches {
  final case class Space(
    space: SpaceId,
    occupants: Vector[EntityId],
    index: Vector[(Int, String, EntityId)],
    factions: Vector[(Int, FactionId, Int)],
    effects: Vector[Vector[Int]],
    children: Vector[(EntityId, Int, EntityId)],
    classes: Vector[Vector[Int]],
    passages: Vector[(TileCoordinate, Vector[String])],
    networks: Vector[Vector[Int]],
    junctions: Vector[(String, TileCoordinate, Vector[NetworkGraph.Link])],
    attachments: Vector[(EntityId, Vector[TileCoordinate], NetworkId)],
    members: Vector[(String, TileCoordinate, Vector[EntityId])],
    queue: Vector[EntityId],
    walkers: Vector[(Int, EntityId)]
  )
}
