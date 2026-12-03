package io.github.sndnv.owe.simulation.scheduling

import java.util.Arrays

private[simulation] final class LongBuffer(initialCapacity: Int) {
  private var values: Array[Long] = new Array[Long](initialCapacity)
  private var count: Int = 0

  def size: Int = count

  def apply(position: Int): Long = values(position)

  def add(value: Long): Unit = {
    if (count == values.length) values = Arrays.copyOf(values, Math.multiplyExact(values.length, 2))
    values(count) = value
    count += 1
  }

  def clear(): Unit =
    count = 0
}
