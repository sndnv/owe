package io.github.sndnv.owe.simulation.store

import io.github.sndnv.owe.api.entity.EntityType

import scala.collection.immutable.SortedMap

final class EntityTypeRegistry(entityTypes: Seq[EntityType]) {
  val types: Vector[EntityType] = entityTypes.toVector

  private val names = types.map(_.name)

  require(names.forall(_.nonEmpty), "Entity type names must not be empty")
  require(
    names.diff(names.distinct).isEmpty,
    s"Duplicate entity type names found: [${names.diff(names.distinct).mkString(", ")}]"
  )
  types.foreach { entityType =>
    val columns = entityType.columns.map(_.name)
    require(columns.forall(_.nonEmpty), s"Column names of entity type [${entityType.name}] must not be empty")
    require(
      columns.diff(columns.distinct).isEmpty,
      s"Duplicate column names found for entity type [${entityType.name}]: [${columns.diff(columns.distinct).mkString(", ")}]"
    )
  }

  val byName: SortedMap[String, EntityType] = SortedMap.from(types.map(entityType => entityType.name -> entityType))

  def indexOf(entityType: EntityType): Int = {
    val index = types.indexWhere(_ eq entityType)
    require(index >= 0, s"Entity type [${entityType.name}] is not registered")
    index
  }
}
