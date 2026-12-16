package io.github.sndnv.owe.runtime.save

import io.github.sndnv.owe.api.core.SpaceId
import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.input.PlayerId
import io.github.sndnv.owe.api.map.MapSize
import io.github.sndnv.owe.api.module.migration.EntityTypeState
import io.github.sndnv.owe.protocol.save.AllocatorSection
import io.github.sndnv.owe.protocol.save.EntityTypeSection
import io.github.sndnv.owe.protocol.save.MapSection
import io.github.sndnv.owe.protocol.save.Save
import io.github.sndnv.owe.protocol.save.SaveHeader
import io.github.sndnv.owe.protocol.save.SpaceSection
import io.github.sndnv.owe.protocol.save.UndoRecordSection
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
          notified = space.notified.map(_.value),
          map = space.map.map(toMapSection),
          undo = space.undo.map(toUndoRecordSection),
          movement = space.movement.map(MovementSections.toSection)
        )
      },
      entityTypes = state.entityTypes.map(toEntityTypeSection)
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
          notified = space.notified.toVector.map(EntityId.fromValue),
          map = space.map.map(toSpaceMap),
          undo = space.undo.toVector.map(toUndoRecord),
          movement = space.movement.map(MovementSections.toState)
        )
      },
      entityTypes = save.entityTypes.toVector.map(toEntityTypeState)
    )

  private def toEntityTypeSection(entityType: EntityTypeState): EntityTypeSection =
    EntityTypeSection(
      name = entityType.name,
      entities = entityType.entities.map(_.value),
      columns = entityType.columns.map(ColumnSections.toSection)
    )

  private def toEntityTypeState(entityType: EntityTypeSection): EntityTypeState =
    EntityTypeState(
      name = entityType.name,
      entities = entityType.entities.toVector.map(EntityId.fromValue),
      columns = entityType.columns.toVector.map(ColumnSections.toState)
    )

  private def toUndoRecordSection(record: SimulationState.UndoRecord): UndoRecordSection =
    UndoRecordSection(
      player = record.player.value,
      sequence = record.sequence,
      tick = record.tick.value,
      price = record.price,
      created = record.created.map(_.value),
      removed = record.removed.map(toEntityTypeSection)
    )

  private def toUndoRecord(record: UndoRecordSection): SimulationState.UndoRecord =
    SimulationState.UndoRecord(
      player = PlayerId(record.player),
      sequence = record.sequence,
      tick = Tick(record.tick),
      price = record.price,
      created = record.created.toVector.map(EntityId.fromValue),
      removed = record.removed.toVector.map(toEntityTypeState)
    )

  private def toMapSection(map: SimulationState.SpaceMap): MapSection =
    MapSection(
      width = map.size.width,
      height = map.size.height,
      heights = map.heights,
      layers = map.layers.map(ColumnSections.toSection),
      versions = map.versions
    )

  private def toSpaceMap(map: MapSection): SimulationState.SpaceMap =
    SimulationState.SpaceMap(
      size = MapSize(width = map.width, height = map.height),
      heights = map.heights.toVector,
      layers = map.layers.toVector.map(ColumnSections.toState),
      versions = map.versions.toVector
    )
}
