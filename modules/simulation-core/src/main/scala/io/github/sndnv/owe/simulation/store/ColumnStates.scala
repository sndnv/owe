package io.github.sndnv.owe.simulation.store

import io.github.sndnv.owe.api.core.FactionId
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.entity.EntityType
import io.github.sndnv.owe.api.entity.column.Column
import io.github.sndnv.owe.api.map.Orientation
import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.api.module.migration.ColumnState
import io.github.sndnv.owe.api.module.migration.EntityTypeState
import io.github.sndnv.owe.api.placement.Candidate

object ColumnStates {
  def capture(store: EntityStore, entityType: EntityType, entities: Vector[EntityId]): EntityTypeState =
    EntityTypeState(
      name = entityType.name,
      entities = entities,
      columns = entityType.columns.toVector.map(column => capture(store = store, column = column, entities = entities))
    )

  def check(store: EntityStore, entityType: EntityType, state: EntityTypeState): Unit =
    writers(store = store, entityType = entityType, state = state): Unit

  def write(store: EntityStore, entityType: EntityType, state: EntityTypeState, entities: Vector[EntityId]): Unit = {
    val assignments = writers(store = store, entityType = entityType, state = state)
    entities.zipWithIndex.foreach((id, position) => assignments.foreach(_(id, position)))
  }

  def candidates(registry: EntityTypeRegistry, state: EntityTypeState): Vector[Candidate] = {
    val entityType = registry.byName(state.name)
    entityType.engineColumns.toVector.flatMap { columns =>
      def values(column: Column.OfInt): Vector[Int] =
        state.columns.collect { case ColumnState.IntValues(name, found) if name == column.name => found }.flatten
      values(columns.origin)
        .lazyZip(values(columns.orientation))
        .lazyZip(values(columns.variant))
        .lazyZip(values(columns.faction))
        .map { (origin, orientation, variant, faction) =>
          Candidate(
            entityType = entityType,
            origin = TileCoordinate.fromValue(origin),
            orientation = Orientation.fromValue(orientation),
            variant = variant,
            faction = FactionId(faction)
          )
        }
    }
  }

  private def capture(store: EntityStore, column: Column, entities: Vector[EntityId]): ColumnState =
    column match {
      case column: Column.OfInt      => ColumnState.IntValues(column.name, entities.map(store.get(column, _)))
      case column: Column.OfFixed    => ColumnState.FixedValues(column.name, entities.map(store.get(column, _)))
      case column: Column.OfLong     => ColumnState.LongValues(column.name, entities.map(store.get(column, _)))
      case column: Column.OfTick     => ColumnState.TickValues(column.name, entities.map(store.get(column, _)))
      case column: Column.OfEntityId => ColumnState.EntityIdValues(column.name, entities.map(store.get(column, _)))
      case column: Column.OfBoolean  => ColumnState.BooleanValues(column.name, entities.map(store.get(column, _)))
    }

  private def writers(store: EntityStore, entityType: EntityType, state: EntityTypeState): Vector[(EntityId, Int) => Unit] = {
    val declared = entityType.columns.toVector.sortBy(_.name)
    val saved = state.columns.sortBy(_.name)
    require(
      saved.map(_.name) == declared.map(_.name),
      s"Saved columns [${saved.map(_.name).mkString(", ")}] of entity type [${entityType.name}] do not match its columns [${declared.map(_.name).mkString(", ")}]"
    )
    declared
      .zip(saved)
      .map((column, values) => writer(store = store, column = column, state = values, entities = state.entities.size))
  }

  private def writer(store: EntityStore, column: Column, state: ColumnState, entities: Int): (EntityId, Int) => Unit =
    (column, state) match {
      case (column: Column.OfInt, ColumnState.IntValues(_, values)) =>
        sized(column = column, values = values, entities = entities)((id, value) =>
          store.set(column = column, id = id, value = value)
        )
      case (column: Column.OfFixed, ColumnState.FixedValues(_, values)) =>
        sized(column = column, values = values, entities = entities)((id, value) =>
          store.set(column = column, id = id, value = value)
        )
      case (column: Column.OfLong, ColumnState.LongValues(_, values)) =>
        sized(column = column, values = values, entities = entities)((id, value) =>
          store.set(column = column, id = id, value = value)
        )
      case (column: Column.OfTick, ColumnState.TickValues(_, values)) =>
        sized(column = column, values = values, entities = entities)((id, value) =>
          store.set(column = column, id = id, value = value)
        )
      case (column: Column.OfEntityId, ColumnState.EntityIdValues(_, values)) =>
        sized(column = column, values = values, entities = entities)((id, value) =>
          store.set(column = column, id = id, value = value)
        )
      case (column: Column.OfBoolean, ColumnState.BooleanValues(_, values)) =>
        sized(column = column, values = values, entities = entities)((id, value) =>
          store.set(column = column, id = id, value = value)
        )
      case _ =>
        throw IllegalArgumentException(
          s"Column [${column.owner.name}.${column.name}] does not match the saved kind [${state.productPrefix}]"
        )
    }

  private def sized[A](
    column: Column,
    values: Vector[A],
    entities: Int
  )(assign: (EntityId, A) => Unit): (EntityId, Int) => Unit = {
    require(
      values.size == entities,
      s"Column [${column.owner.name}.${column.name}] has [${values.size}] values for [$entities] entities"
    )
    (id, position) => assign(id, values(position))
  }
}
