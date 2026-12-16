package io.github.sndnv.owe.simulation.context

import io.github.sndnv.owe.api.core.FactionId
import io.github.sndnv.owe.api.core.Fixed
import io.github.sndnv.owe.api.core.SpaceId
import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.effect.AreaEffect
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.entity.EntityType
import io.github.sndnv.owe.api.map.MapSize
import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.api.map.TileLayer
import io.github.sndnv.owe.api.map.TileRectangle
import io.github.sndnv.owe.api.movement.Location
import io.github.sndnv.owe.api.movement.MovementStatus
import io.github.sndnv.owe.api.movement.NetworkId
import io.github.sndnv.owe.api.movement.Position
import io.github.sndnv.owe.api.movement.Segment
import io.github.sndnv.owe.api.placement.Placed
import io.github.sndnv.owe.simulation.map.SpaceTiles

private[simulation] trait BoundMapReads {
  protected def tiles: Option[SpaceTiles]

  protected def requireBound(): Unit

  def space: SpaceId

  def mapSize: Option[MapSize] = {
    requireBound()
    tiles.map(_.mapStore.size)
  }

  def height(tile: TileCoordinate): Int = boundTiles.mapStore.height(tile)

  def get(layer: TileLayer.OfInt, tile: TileCoordinate): Int = boundTiles.mapStore.get(layer, tile)
  def get(layer: TileLayer.OfFixed, tile: TileCoordinate): Fixed = boundTiles.mapStore.get(layer, tile)
  def get(layer: TileLayer.OfLong, tile: TileCoordinate): Long = boundTiles.mapStore.get(layer, tile)
  def get(layer: TileLayer.OfTick, tile: TileCoordinate): Tick = boundTiles.mapStore.get(layer, tile)
  def get(layer: TileLayer.OfEntityId, tile: TileCoordinate): EntityId = boundTiles.mapStore.get(layer, tile)
  def get(layer: TileLayer.OfBoolean, tile: TileCoordinate): Boolean = boundTiles.mapStore.get(layer, tile)

  def occupant(tile: TileCoordinate): EntityId = boundTiles.occupant(tile)

  def placementOf(entity: EntityId): Placed = boundTiles.placementOf(entity)

  def childrenOf(parent: EntityId): Vector[EntityId] = boundTiles.childrenOf(parent)

  def foreach(entityType: EntityType, area: TileRectangle)(visit: EntityId => Unit): Unit =
    boundTiles.foreach(entityType, area)(visit)

  def foreach(entityType: EntityType, area: TileRectangle, network: NetworkId)(visit: EntityId => Unit): Unit =
    boundTiles.foreach(entityType = entityType, area = area, network = network)(visit)

  def attachmentsOf(entity: EntityId): Vector[TileCoordinate] = boundTiles.attachmentsOf(entity)

  def networkOf(entity: EntityId): NetworkId = boundTiles.networkOf(entity)

  def locationOf(entity: EntityId): Location = boundTiles.locationOf(entity)

  def statusOf(entity: EntityId): MovementStatus = boundTiles.statusOf(entity)

  def targetOf(entity: EntityId): EntityId = boundTiles.targetOf(entity)

  def positionOf(entity: EntityId): Position = boundTiles.positionOf(entity)

  def segmentOf(entity: EntityId): Option[Segment] = boundTiles.segmentOf(entity)

  def factionCount(chunk: Int, faction: FactionId): Int = boundTiles.factionCount(chunk, faction)

  def effect(effect: AreaEffect, tile: TileCoordinate): Int = boundTiles.effect(effect, tile)

  protected def boundTiles: SpaceTiles = {
    requireBound()
    tiles match {
      case Some(spaceTiles) => spaceTiles
      case None             => throw IllegalStateException(s"Space [${space.value}] has no map")
    }
  }
}
