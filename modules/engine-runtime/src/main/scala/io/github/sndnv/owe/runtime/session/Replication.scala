package io.github.sndnv.owe.runtime.session

import io.github.sndnv.owe.api.core.Fixed
import io.github.sndnv.owe.api.core.SpaceId
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.entity.EntityType
import io.github.sndnv.owe.api.entity.column.Column
import io.github.sndnv.owe.api.map.MapSize
import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.api.map.TileLayer
import io.github.sndnv.owe.api.map.TileRectangle
import io.github.sndnv.owe.api.module.migration.ColumnState
import io.github.sndnv.owe.api.movement.Location
import io.github.sndnv.owe.api.system.SystemView
import io.github.sndnv.owe.api.text.TextArg
import io.github.sndnv.owe.api.text.TextRef
import io.github.sndnv.owe.protocol.save.ColumnKind
import io.github.sndnv.owe.protocol.session.CapabilityKind
import io.github.sndnv.owe.protocol.session.ChunkRecord
import io.github.sndnv.owe.protocol.session.ChunkSummary
import io.github.sndnv.owe.protocol.session.EntityRecord
import io.github.sndnv.owe.protocol.session.EntityTypeDescription
import io.github.sndnv.owe.protocol.session.FieldRecord
import io.github.sndnv.owe.protocol.session.InspectedEntity
import io.github.sndnv.owe.protocol.session.LocationRecord
import io.github.sndnv.owe.protocol.session.LoopState
import io.github.sndnv.owe.protocol.session.MobileRecord
import io.github.sndnv.owe.protocol.session.PlacedRecord
import io.github.sndnv.owe.protocol.session.Rectangle
import io.github.sndnv.owe.protocol.session.SegmentRecord
import io.github.sndnv.owe.protocol.session.SpaceDescription
import io.github.sndnv.owe.protocol.session.Tile
import io.github.sndnv.owe.protocol.session.TileLayerDescription
import io.github.sndnv.owe.protocol.session.Welcome
import io.github.sndnv.owe.runtime.loop.TickLoop
import io.github.sndnv.owe.runtime.save.ColumnSections
import io.github.sndnv.owe.runtime.save.SaveFormat
import io.github.sndnv.owe.simulation.Simulation

import java.math.BigDecimal
import scala.collection.immutable.SortedMap
import scala.collection.mutable

private[session] object Replication {
  private val FixedOne: BigDecimal = BigDecimal.valueOf(Fixed.fromInt(1).raw.toLong)

  def welcome(access: TickLoop.Access, capabilities: Set[SessionHub.Capability], maxRate: Int): Welcome = {
    val simulation = access.simulation
    val module = simulation.module
    Welcome(
      engineSchema = SaveFormat.SchemaVersion,
      engineBehavior = Simulation.BehaviorVersion,
      module = module.id.value,
      moduleSchema = module.schemaVersion,
      moduleBehavior = module.behaviorVersion,
      player = SessionHub.Player.value,
      capabilities = SessionHub.Capability.values.toVector.filter(capabilities.contains).map(kindOf),
      tickNanos = access.settings.tickDuration.toNanos,
      chunkSize = MapSize.ChunkSize,
      spaces = simulation.spaces.map { space =>
        val size = simulation.inspect(space)(_.mapSize)
        SpaceDescription(id = space.value, width = size.fold(0)(_.width), height = size.fold(0)(_.height))
      },
      entityTypes = module.entityTypes.map { entityType =>
        EntityTypeDescription(
          name = entityType.name,
          phase = entityType.phase.toString,
          placed = entityType.placement.isDefined,
          mobile = entityType.movement.isDefined
        )
      },
      tileLayers = module.tileLayers.map(layer => TileLayerDescription(name = layer.name, kind = kindOf(layer))),
      movementLayers = module.movementLayers.map(_.name),
      actionKinds = module.actionHandlers.map(_.kind.name),
      tick = simulation.tick.value,
      loop = Some(loopState(access.state)),
      maxRate = maxRate
    )
  }

  def loopState(state: TickLoop.State): LoopState =
    LoopState(paused = state.paused, speed = state.speed, checkpoints = state.checkpoints.map(_.value))

  def clip(viewport: Rectangle, size: MapSize): Option[TileRectangle] = {
    val left = Math.max(viewport.x, 0)
    val top = Math.max(viewport.y, 0)
    val right = Math.min(viewport.x + viewport.width, size.width)
    val bottom = Math.min(viewport.y + viewport.height, size.height)
    Option.when(left < right && top < bottom)(
      TileRectangle(origin = TileCoordinate(x = left, y = top), width = right - left, height = bottom - top)
    )
  }

  def chunksOf(size: MapSize, area: TileRectangle): Vector[Int] = {
    val rows = (area.origin.y / MapSize.ChunkSize) to (area.origin.y + area.height - 1) / MapSize.ChunkSize
    val columns = (area.origin.x / MapSize.ChunkSize) to (area.origin.x + area.width - 1) / MapSize.ChunkSize
    rows.toVector.flatMap(row => columns.map(column => row * size.chunkColumns + column))
  }

  def entities(simulation: Simulation, space: SpaceId, area: TileRectangle): SortedMap[Long, EntityRecord] =
    simulation.inspect(space) { view =>
      val found = mutable.TreeMap.empty[Long, EntityRecord]
      simulation.module.entityTypes.foreach { entityType =>
        if (entityType.placement.isDefined)
          view.foreach(entityType, area) { entity =>
            found.update(entity.value, placed(simulation = simulation, view = view, entity = entity))
          }
        else view.foreach(entityType, area)(entity => found.update(entity.value, mobile(view, entity)))
      }
      SortedMap.from(found)
    }

  def records(simulation: Simulation, space: SpaceId, entities: Iterable[EntityId]): SortedMap[Long, EntityRecord] =
    simulation.inspect(space) { view =>
      SortedMap.from(entities.flatMap { entity =>
        val entityType = view.typeOf(entity)
        if (entityType.placement.isDefined) Some(entity.value -> placed(simulation = simulation, view = view, entity = entity))
        else Option.when(entityType.movement.isDefined)(entity.value -> mobile(view, entity))
      })
    }

  def inspected(simulation: Simulation, space: SpaceId, entities: Iterable[EntityId]): SortedMap[Long, InspectedEntity] =
    simulation.inspect(space) { view =>
      SortedMap.from(entities.map { entity =>
        val entityType = view.typeOf(entity)
        entity.value -> InspectedEntity(
          id = entity.value,
          `type` = entityType.name,
          fields = entityType.columns.map(column => field(view = view, column = column, entity = entity))
        )
      })
    }

  def chunk(
    simulation: Simulation,
    space: SpaceId,
    size: MapSize,
    chunk: Int,
    version: Long,
    overlays: Vector[TileLayer]
  ): ChunkRecord =
    simulation.inspect(space) { view =>
      val bounds = size.chunkBounds(chunk)
      val tiles = (bounds.origin.y until bounds.origin.y + bounds.height).toVector.flatMap { y =>
        (bounds.origin.x until bounds.origin.x + bounds.width).map(x => TileCoordinate(x = x, y = y))
      }
      ChunkRecord(
        x = chunk % size.chunkColumns,
        y = chunk / size.chunkColumns,
        version = version,
        heights = tiles.map(view.height),
        layers = overlays.map(layer => ColumnSections.toSection(values(view = view, layer = layer, tiles = tiles)))
      )
    }

  def summary(simulation: Simulation, space: SpaceId, size: MapSize, chunk: Int): ChunkSummary =
    simulation.inspect(space) { view =>
      val bounds = size.chunkBounds(chunk)
      def count(types: Seq[EntityType]): Int = {
        var total = 0
        types.foreach(entityType => view.foreach(entityType, bounds)(_ => total += 1))
        total
      }
      val (placed, other) = simulation.module.entityTypes.partition(_.placement.isDefined)
      ChunkSummary(
        x = chunk % size.chunkColumns,
        y = chunk / size.chunkColumns,
        placed = count(placed),
        walkers = count(other)
      )
    }

  def hud(simulation: Simulation, space: SpaceId, loop: LoopState): Vector[TextRef] =
    simulation.inspect(space) { view =>
      Vector(
        TextRef(key = "owe.hud.tick", args = Vector(TextArg.Number(simulation.tick.value))),
        if (loop.paused) TextRef(key = "owe.hud.paused")
        else TextRef(key = "owe.hud.running", args = Vector(TextArg.Number(loop.speed.toLong))),
        TextRef(key = "owe.hud.space", args = Vector(TextArg.Number(space.value.toLong)))
      ) ++ simulation.module.entityTypes.map(entityType => entityType -> view.count(entityType)).collect {
        case (entityType, count) if count > 0 =>
          TextRef(
            key = "owe.hud.count",
            args = Vector(TextArg.Text(TextRef(key = entityType.name)), TextArg.Number(count.toLong))
          )
      }
    }

  private def placed(simulation: Simulation, view: SystemView, entity: EntityId): EntityRecord = {
    val placement = view.placementOf(entity)
    EntityRecord(
      id = entity.value,
      `type` = view.typeOf(entity).name,
      body = EntityRecord.Body.Placed(
        PlacedRecord(
          x = placement.origin.x,
          y = placement.origin.y,
          orientation = placement.orientation.ordinal,
          variant = placement.variant,
          footprint = simulation.footprintOf(space = view.space, entity = entity).map(tile => Tile(x = tile.x, y = tile.y)),
          parent = placement.parent.value,
          faction = placement.faction.value
        )
      )
    )
  }

  private def mobile(view: SystemView, entity: EntityId): EntityRecord =
    EntityRecord(
      id = entity.value,
      `type` = view.typeOf(entity).name,
      body = EntityRecord.Body.Mobile(
        MobileRecord(
          location = Some(locationOf(view.locationOf(entity))),
          status = view.statusOf(entity).toString,
          segment = view.segmentOf(entity).map { segment =>
            SegmentRecord(
              from = Some(locationOf(segment.from)),
              to = Some(locationOf(segment.to)),
              start = segment.start.value,
              end = segment.end.value
            )
          },
          target = view.targetOf(entity).value
        )
      )
    )

  private def field(view: SystemView, column: Column, entity: EntityId): FieldRecord =
    column match {
      case found: Column.OfInt =>
        val value = view.get(found, entity)
        FieldRecord(name = found.name, kind = ColumnKind.COLUMN_KIND_INT, raw = value.toLong, text = value.toString)
      case found: Column.OfFixed =>
        val value = view.get(found, entity)
        FieldRecord(
          name = found.name,
          kind = ColumnKind.COLUMN_KIND_FIXED,
          raw = value.raw.toLong,
          text = BigDecimal.valueOf(value.raw.toLong).divide(FixedOne).toPlainString
        )
      case found: Column.OfLong =>
        val value = view.get(found, entity)
        FieldRecord(name = found.name, kind = ColumnKind.COLUMN_KIND_LONG, raw = value, text = value.toString)
      case found: Column.OfTick =>
        val value = view.get(found, entity).value
        FieldRecord(name = found.name, kind = ColumnKind.COLUMN_KIND_TICK, raw = value, text = value.toString)
      case found: Column.OfEntityId =>
        val value = view.get(found, entity).value
        FieldRecord(name = found.name, kind = ColumnKind.COLUMN_KIND_ENTITY_ID, raw = value, text = value.toString)
      case found: Column.OfBoolean =>
        val value = view.get(found, entity)
        FieldRecord(
          name = found.name,
          kind = ColumnKind.COLUMN_KIND_BOOLEAN,
          raw = if (value) 1L else 0L,
          text = value.toString
        )
    }

  private def locationOf(location: Location): LocationRecord =
    LocationRecord(layer = location.layer, x = location.tile.x, y = location.tile.y)

  private def values(view: SystemView, layer: TileLayer, tiles: Vector[TileCoordinate]): ColumnState =
    layer match {
      case found: TileLayer.OfInt      => ColumnState.IntValues(found.name, tiles.map(view.get(found, _)))
      case found: TileLayer.OfFixed    => ColumnState.FixedValues(found.name, tiles.map(view.get(found, _)))
      case found: TileLayer.OfLong     => ColumnState.LongValues(found.name, tiles.map(view.get(found, _)))
      case found: TileLayer.OfTick     => ColumnState.TickValues(found.name, tiles.map(view.get(found, _)))
      case found: TileLayer.OfEntityId => ColumnState.EntityIdValues(found.name, tiles.map(view.get(found, _)))
      case found: TileLayer.OfBoolean  => ColumnState.BooleanValues(found.name, tiles.map(view.get(found, _)))
    }

  private def kindOf(layer: TileLayer): ColumnKind =
    layer match {
      case _: TileLayer.OfInt      => ColumnKind.COLUMN_KIND_INT
      case _: TileLayer.OfFixed    => ColumnKind.COLUMN_KIND_FIXED
      case _: TileLayer.OfLong     => ColumnKind.COLUMN_KIND_LONG
      case _: TileLayer.OfTick     => ColumnKind.COLUMN_KIND_TICK
      case _: TileLayer.OfEntityId => ColumnKind.COLUMN_KIND_ENTITY_ID
      case _: TileLayer.OfBoolean  => ColumnKind.COLUMN_KIND_BOOLEAN
    }

  private def kindOf(capability: SessionHub.Capability): CapabilityKind =
    capability match {
      case SessionHub.Capability.Observe => CapabilityKind.CAPABILITY_KIND_OBSERVE
      case SessionHub.Capability.Input   => CapabilityKind.CAPABILITY_KIND_INPUT
      case SessionHub.Capability.Control => CapabilityKind.CAPABILITY_KIND_CONTROL
      case SessionHub.Capability.Debug   => CapabilityKind.CAPABILITY_KIND_DEBUG
    }
}
