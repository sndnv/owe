package io.github.sndnv.owe.runtime.save

import io.github.sndnv.owe.api.core.Fixed
import io.github.sndnv.owe.api.core.SpaceId
import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.module.migration.ColumnState
import io.github.sndnv.owe.api.module.migration.EntityTypeState
import io.github.sndnv.owe.protocol.save.AllocatorSection
import io.github.sndnv.owe.protocol.save.ColumnKind
import io.github.sndnv.owe.protocol.save.ColumnSection
import io.github.sndnv.owe.protocol.save.EntityTypeSection
import io.github.sndnv.owe.protocol.save.Save
import io.github.sndnv.owe.protocol.save.SaveHeader
import io.github.sndnv.owe.protocol.save.SpaceSection
import io.github.sndnv.owe.simulation.SimulationState

private[runtime] object SaveSections {
  def toSave(header: SaveHeader, state: SimulationState): Save =
    Save(
      header = Some(header),
      tick = state.tick.value,
      allocator = Some(AllocatorSection(generations = state.allocator.generations, free = state.allocator.free)),
      spaces = state.spaces.map { space =>
        SpaceSection(
          id = space.space.value,
          entities = space.entities.map(_.value),
          wakeEntities = space.wakes.map(_._1.value),
          wakeTicks = space.wakes.map(_._2.value),
          notified = space.notified.map(_.value)
        )
      },
      entityTypes = state.entityTypes.map { entityType =>
        EntityTypeSection(
          name = entityType.name,
          entities = entityType.entities.map(_.value),
          columns = entityType.columns.map(toColumnSection)
        )
      }
    )

  def toState(save: Save): SimulationState =
    SimulationState(
      tick = Tick(save.tick),
      seed = save.getHeader.seed,
      allocator =
        SimulationState.Allocator(generations = save.getAllocator.generations.toVector, free = save.getAllocator.free.toVector),
      spaces = save.spaces.toVector.map { space =>
        require(
          space.wakeEntities.size == space.wakeTicks.size,
          s"Wake-ups of space [${space.id}] have [${space.wakeEntities.size}] entities but [${space.wakeTicks.size}] ticks"
        )
        SimulationState.Space(
          space = SpaceId(space.id),
          entities = space.entities.toVector.map(EntityId.fromValue),
          wakes = space.wakeEntities.toVector.lazyZip(space.wakeTicks).map((id, tick) => EntityId.fromValue(id) -> Tick(tick)),
          notified = space.notified.toVector.map(EntityId.fromValue)
        )
      },
      entityTypes = save.entityTypes.toVector.map { entityType =>
        EntityTypeState(
          name = entityType.name,
          entities = entityType.entities.toVector.map(EntityId.fromValue),
          columns = entityType.columns.toVector.map(toColumnState)
        )
      }
    )

  private def toColumnSection(column: ColumnState): ColumnSection =
    column match {
      case ColumnState.IntValues(name, values)   => ColumnSection(name, ColumnKind.COLUMN_KIND_INT, ints = values)
      case ColumnState.FixedValues(name, values) => ColumnSection(name, ColumnKind.COLUMN_KIND_FIXED, ints = values.map(_.raw))
      case ColumnState.LongValues(name, values)  => ColumnSection(name, ColumnKind.COLUMN_KIND_LONG, longs = values)
      case ColumnState.TickValues(name, values)  => ColumnSection(name, ColumnKind.COLUMN_KIND_TICK, longs = values.map(_.value))
      case ColumnState.EntityIdValues(name, values) =>
        ColumnSection(name, ColumnKind.COLUMN_KIND_ENTITY_ID, longs = values.map(_.value))
      case ColumnState.BooleanValues(name, values) => ColumnSection(name, ColumnKind.COLUMN_KIND_BOOLEAN, booleans = values)
    }

  private def toColumnState(column: ColumnSection): ColumnState =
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
