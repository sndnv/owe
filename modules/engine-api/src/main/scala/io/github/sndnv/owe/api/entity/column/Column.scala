package io.github.sndnv.owe.api.entity.column

import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.entity.TypeKey

sealed trait Column {
  def owner: TypeKey
  def name: String
  def position: Int
  def writer: ColumnWriter
}

object Column {
  sealed trait IntBacked extends Column

  sealed trait LongBacked extends Column {
    def default: Long
  }

  final class OfInt private[api] (val owner: TypeKey, val name: String, val position: Int, val writer: ColumnWriter)
      extends IntBacked

  final class OfFixed private[api] (val owner: TypeKey, val name: String, val position: Int, val writer: ColumnWriter)
      extends IntBacked

  final class OfLong private[api] (val owner: TypeKey, val name: String, val position: Int, val writer: ColumnWriter)
      extends LongBacked {
    override def default: Long = 0L
  }

  final class OfTick private[api] (val owner: TypeKey, val name: String, val position: Int, val writer: ColumnWriter)
      extends LongBacked {
    override def default: Long = 0L
  }

  final class OfEntityId private[api] (val owner: TypeKey, val name: String, val position: Int, val writer: ColumnWriter)
      extends LongBacked {
    override def default: Long = EntityId.Empty.value
  }

  final class OfBoolean private[api] (val owner: TypeKey, val name: String, val position: Int, val writer: ColumnWriter)
      extends Column
}
