package io.github.sndnv.owe.runtime.save

import io.github.sndnv.owe.api.core.Fixed
import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.module.migration.ColumnState
import io.github.sndnv.owe.protocol.save.ColumnKind
import io.github.sndnv.owe.protocol.save.ColumnSection

private[runtime] object ColumnSections {
  def toSection(column: ColumnState): ColumnSection =
    column match {
      case ColumnState.IntValues(name, values) =>
        ColumnSection(name = name, kind = ColumnKind.COLUMN_KIND_INT, ints = values)
      case ColumnState.FixedValues(name, values) =>
        ColumnSection(name = name, kind = ColumnKind.COLUMN_KIND_FIXED, ints = values.map(_.raw))
      case ColumnState.LongValues(name, values) =>
        ColumnSection(name = name, kind = ColumnKind.COLUMN_KIND_LONG, longs = values)
      case ColumnState.TickValues(name, values) =>
        ColumnSection(name = name, kind = ColumnKind.COLUMN_KIND_TICK, longs = values.map(_.value))
      case ColumnState.EntityIdValues(name, values) =>
        ColumnSection(name = name, kind = ColumnKind.COLUMN_KIND_ENTITY_ID, longs = values.map(_.value))
      case ColumnState.BooleanValues(name, values) =>
        ColumnSection(name = name, kind = ColumnKind.COLUMN_KIND_BOOLEAN, booleans = values)
    }

  def toState(column: ColumnSection): ColumnState =
    column.kind match {
      case ColumnKind.COLUMN_KIND_INT       => ColumnState.IntValues(column.name, column.ints.toVector)
      case ColumnKind.COLUMN_KIND_FIXED     => ColumnState.FixedValues(column.name, column.ints.toVector.map(Fixed.fromRaw))
      case ColumnKind.COLUMN_KIND_LONG      => ColumnState.LongValues(column.name, column.longs.toVector)
      case ColumnKind.COLUMN_KIND_TICK      => ColumnState.TickValues(column.name, column.longs.toVector.map(Tick(_)))
      case ColumnKind.COLUMN_KIND_ENTITY_ID =>
        ColumnState.EntityIdValues(column.name, column.longs.toVector.map(EntityId.fromValue))
      case ColumnKind.COLUMN_KIND_BOOLEAN => ColumnState.BooleanValues(column.name, column.booleans.toVector)
      case other => throw IllegalArgumentException(s"Column [${column.name}] has an unknown kind [$other]")
    }
}
