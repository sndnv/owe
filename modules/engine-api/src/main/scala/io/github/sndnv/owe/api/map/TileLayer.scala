package io.github.sndnv.owe.api.map

import io.github.sndnv.owe.api.entity.EntityId

sealed trait TileLayer {
  def name: String
  def position: Int
}

object TileLayer {
  sealed trait IntBacked extends TileLayer

  sealed trait LongBacked extends TileLayer {
    def default: Long
  }

  final class OfInt private[api] (val name: String, val position: Int) extends IntBacked

  final class OfFixed private[api] (val name: String, val position: Int) extends IntBacked

  final class OfLong private[api] (val name: String, val position: Int) extends LongBacked {
    override def default: Long = 0L
  }

  final class OfTick private[api] (val name: String, val position: Int) extends LongBacked {
    override def default: Long = 0L
  }

  final class OfEntityId private[api] (val name: String, val position: Int) extends LongBacked {
    override def default: Long = EntityId.Empty.value
  }

  final class OfBoolean private[api] (val name: String, val position: Int) extends TileLayer
}
