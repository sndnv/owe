package io.github.sndnv.owe.simulation.store

import io.github.sndnv.owe.api.entity.EntityType
import io.github.sndnv.owe.api.entity.column.Column

import java.util.Arrays

private[simulation] final class TypeStorage(val entityType: EntityType, initialCapacity: Int) {
  private val longDefaults: Array[Long] =
    entityType.columns.collect { case column: Column.LongBacked => column }.sortBy(_.position).map(_.default).toArray

  private var intValues: Array[Array[Int]] =
    Array.fill(entityType.columns.count(_.isInstanceOf[Column.IntBacked]))(new Array[Int](initialCapacity))

  private var longValues: Array[Array[Long]] = Array.fill(longDefaults.length)(new Array[Long](initialCapacity))

  private var booleanValues: Array[Array[Boolean]] =
    Array.fill(entityType.columns.count(_.isInstanceOf[Column.OfBoolean]))(new Array[Boolean](initialCapacity))

  private var free: Array[Int] = new Array[Int](initialCapacity)
  private var freeCount: Int = 0
  private var highWater: Int = 0
  private var capacity: Int = initialCapacity

  def ints: Array[Array[Int]] = intValues

  def longs: Array[Array[Long]] = longValues

  def booleans: Array[Array[Boolean]] = booleanValues

  def acquire(): Int = {
    val slot =
      if (freeCount > 0) {
        freeCount -= 1
        free(freeCount)
      } else {
        if (highWater == capacity) grow()
        highWater += 1
        highWater - 1
      }
    intValues.foreach(_(slot) = 0)
    longValues.indices.foreach(position => longValues(position)(slot) = longDefaults(position))
    booleanValues.foreach(_(slot) = false)
    slot
  }

  def release(slot: Int): Unit = {
    free(freeCount) = slot
    freeCount += 1
  }

  private def grow(): Unit = {
    capacity = Math.multiplyExact(capacity, 2)
    intValues = intValues.map(Arrays.copyOf(_, capacity))
    longValues = longValues.map(Arrays.copyOf(_, capacity))
    booleanValues = booleanValues.map(Arrays.copyOf(_, capacity))
    free = Arrays.copyOf(free, capacity)
  }
}
