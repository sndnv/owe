package io.github.sndnv.owe.simulation.store

import io.github.sndnv.owe.api.entity.EntityType
import io.github.sndnv.owe.api.entity.column.ColumnWriter
import io.github.sndnv.owe.api.placement.Placement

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
    val reserved =
      entityType.columns.filter(column =>
        column.name.startsWith(EntityTypeRegistry.ReservedPrefix) || column.writer == ColumnWriter.Engine
      )
    require(
      reserved == entityType.engineColumns.toSeq.flatMap(_.all),
      s"Columns [${reserved.map(_.name).mkString(", ")}] of entity type [${entityType.name}] are reserved for the engine"
    )
  }

  val byName: SortedMap[String, EntityType] = SortedMap.from(types.map(entityType => entityType.name -> entityType))

  types.foreach { entityType =>
    entityType.placement.toVector.flatMap(_.variants).flatMap(_.slots).flatMap(_.types).foreach { name =>
      require(
        byName.get(name).exists(_.placement.isDefined),
        s"Slots of entity type [${entityType.name}] allow [$name], which is not a placeable entity type"
      )
    }
  }
  types.flatMap(_.placement).filter(_.assembly == Placement.Assembly.Atomic).flatMap(_.variants).flatMap(_.slots).foreach {
    slot =>
      require(
        byName(slot.types.head).placement.map(_.assembly).contains(Placement.Assembly.Slotted),
        s"Atomic structures cannot fill their slots with [${slot.types.head}], which is atomic too"
      )
  }

  def indexOf(entityType: EntityType): Int = {
    val index = types.indexWhere(_ eq entityType)
    require(index >= 0, s"Entity type [${entityType.name}] is not registered")
    index
  }
}

object EntityTypeRegistry {
  val ReservedPrefix: String = "owe."
}
