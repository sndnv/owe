package io.github.sndnv.owe.api.entity

import io.github.sndnv.owe.api.core.FactionId
import io.github.sndnv.owe.api.core.Fixed
import io.github.sndnv.owe.api.core.SpaceId
import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.effect.AreaEffect
import io.github.sndnv.owe.api.entity.column.Column
import io.github.sndnv.owe.api.event.Event
import io.github.sndnv.owe.api.log.SimulationLog
import io.github.sndnv.owe.api.map.MapSize
import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.api.map.TileLayer
import io.github.sndnv.owe.api.map.TileRectangle
import io.github.sndnv.owe.api.movement.Goal
import io.github.sndnv.owe.api.movement.Hub
import io.github.sndnv.owe.api.movement.Location
import io.github.sndnv.owe.api.movement.MovementStatus
import io.github.sndnv.owe.api.movement.NetworkId
import io.github.sndnv.owe.api.movement.Position
import io.github.sndnv.owe.api.movement.Roaming
import io.github.sndnv.owe.api.movement.Segment
import io.github.sndnv.owe.api.placement.Placed
import io.github.sndnv.owe.api.placement.SplitPart
import io.github.sndnv.owe.api.random.RandomPurpose
import io.github.sndnv.owe.api.random.RandomStream
import io.github.sndnv.owe.api.system.SystemView

trait EntityContext {
  def self: EntityId
  def tick: Tick
  def space: SpaceId

  def get(column: Column.OfInt): Int
  def get(column: Column.OfFixed): Fixed
  def get(column: Column.OfLong): Long
  def get(column: Column.OfTick): Tick
  def get(column: Column.OfEntityId): EntityId
  def get(column: Column.OfBoolean): Boolean

  def set(column: Column.OfInt, value: Int): Unit
  def set(column: Column.OfFixed, value: Fixed): Unit
  def set(column: Column.OfLong, value: Long): Unit
  def set(column: Column.OfTick, value: Tick): Unit
  def set(column: Column.OfEntityId, value: EntityId): Unit
  def set(column: Column.OfBoolean, value: Boolean): Unit

  def mapSize: Option[MapSize]

  def height(tile: TileCoordinate): Int

  def get(layer: TileLayer.OfInt, tile: TileCoordinate): Int
  def get(layer: TileLayer.OfFixed, tile: TileCoordinate): Fixed
  def get(layer: TileLayer.OfLong, tile: TileCoordinate): Long
  def get(layer: TileLayer.OfTick, tile: TileCoordinate): Tick
  def get(layer: TileLayer.OfEntityId, tile: TileCoordinate): EntityId
  def get(layer: TileLayer.OfBoolean, tile: TileCoordinate): Boolean

  def occupant(tile: TileCoordinate): EntityId

  def placementOf(entity: EntityId): Placed

  def childrenOf(parent: EntityId): Vector[EntityId]

  def foreach(entityType: EntityType, area: TileRectangle)(visit: EntityId => Unit): Unit

  def foreach(entityType: EntityType, area: TileRectangle, network: NetworkId)(visit: EntityId => Unit): Unit

  def attachmentsOf(entity: EntityId): Vector[TileCoordinate]

  def networkOf(entity: EntityId): NetworkId

  def locationOf(entity: EntityId): Location

  def statusOf(entity: EntityId): MovementStatus

  def targetOf(entity: EntityId): EntityId

  def positionOf(entity: EntityId): Position

  def segmentOf(entity: EntityId): Option[Segment]

  def factionCount(chunk: Int, faction: FactionId): Int

  def effect(effect: AreaEffect, tile: TileCoordinate): Int

  def random(purpose: RandomPurpose): RandomStream

  def despawn(): Unit

  def emit(event: Event): Unit

  def log: SimulationLog
}

object EntityContext {
  trait Receive extends EntityContext

  trait Update extends EntityContext {
    def get(column: Column.OfInt, entity: EntityId): Int
    def get(column: Column.OfFixed, entity: EntityId): Fixed
    def get(column: Column.OfLong, entity: EntityId): Long
    def get(column: Column.OfTick, entity: EntityId): Tick
    def get(column: Column.OfEntityId, entity: EntityId): EntityId
    def get(column: Column.OfBoolean, entity: EntityId): Boolean

    def isAlive(entity: EntityId): Boolean

    def send(target: EntityId, message: Message): Unit

    def route(goal: Goal, priority: Int, shared: Boolean): Unit

    def roam(roaming: Roaming, home: EntityId, priority: Int): Unit

    def stamp(layer: TileLayer.OfInt, range: Int, value: Int): Unit

    def stamp(layer: TileLayer.OfLong, range: Int, value: Long): Unit

    def stamp(layer: TileLayer.OfTick, range: Int, value: Tick): Unit

    def declareHub(layer: String, profile: String, direction: Hub.Direction): Unit

    def removeHub(layer: String, profile: String, direction: Hub.Direction): Unit

    def spawn(entityType: EntityType, wake: WakeRequest)(initializer: SpawnContext => Unit): Unit

    def grow(variant: Int): Unit

    def merge(others: Vector[EntityId], variant: Int)(onMerge: (SystemView, SpawnContext) => Unit): Unit

    def split(variant: Int, parts: Vector[SplitPart])(onSplit: (SystemView, SpawnContext) => Unit): Unit
  }
}
