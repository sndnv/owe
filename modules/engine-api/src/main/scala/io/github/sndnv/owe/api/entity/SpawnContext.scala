package io.github.sndnv.owe.api.entity

import io.github.sndnv.owe.api.core.Fixed
import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.entity.column.Column
import io.github.sndnv.owe.api.map.TileCoordinate

trait SpawnContext {
  def self: EntityId

  def locate(layer: String, tile: TileCoordinate): Unit

  def set(column: Column.OfInt, value: Int): Unit
  def set(column: Column.OfFixed, value: Fixed): Unit
  def set(column: Column.OfLong, value: Long): Unit
  def set(column: Column.OfTick, value: Tick): Unit
  def set(column: Column.OfEntityId, value: EntityId): Unit
  def set(column: Column.OfBoolean, value: Boolean): Unit
}
