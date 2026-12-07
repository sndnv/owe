package io.github.sndnv.owe.api.entity

opaque type EntityId = Long

object EntityId {
  val Empty: EntityId = -1L

  def apply(index: Int, generation: Int): EntityId = {
    require(index >= 0, s"Entity index must not be negative but [$index] provided")
    require(generation >= 0, s"Entity generation must not be negative but [$generation] provided")
    (generation.toLong << 32) | index.toLong
  }

  def fromValue(value: Long): EntityId = {
    require(value == Empty || (value >= 0L && value.toInt >= 0), s"Invalid entity ID value [$value] provided")
    value
  }

  extension (id: EntityId) {
    def index: Int = id.toInt
    def generation: Int = (id >>> 32).toInt
    def value: Long = id
    def isEmpty: Boolean = id == Empty
  }

  def compare(a: EntityId, b: EntityId): Int = {
    val byIndex = Integer.compare(a.index, b.index)
    if (byIndex != 0) byIndex else Integer.compare(a.generation, b.generation)
  }

  given Ordering[EntityId] = (a: EntityId, b: EntityId) => compare(a, b)
}
