package io.github.sndnv.owe.simulation.map

import io.github.sndnv.owe.api.core.FactionId
import io.github.sndnv.owe.api.core.SpaceId
import io.github.sndnv.owe.api.effect.AreaEffect
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.entity.EntityType
import io.github.sndnv.owe.api.map.MapSize
import io.github.sndnv.owe.api.map.Orientation
import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.api.map.TileRectangle
import io.github.sndnv.owe.api.placement.Placed
import io.github.sndnv.owe.api.placement.Placement
import io.github.sndnv.owe.simulation.SimulationCaches
import io.github.sndnv.owe.simulation.store.EntityStore
import io.github.sndnv.owe.simulation.store.EntityTypeRegistry

import scala.collection.mutable

final class SpaceTiles(
  val mapStore: MapStore,
  store: EntityStore,
  registry: EntityTypeRegistry,
  effects: EffectRegistry,
  space: SpaceId
) {
  private val size = mapStore.size
  private val occupants: Array[Long] = Array.fill(size.chunkCount * MapStore.ChunkTiles)(EntityId.Empty.value)
  private val sums: Vector[Array[Int]] = effects.effects.map(_ => Array.fill(size.chunkCount * MapStore.ChunkTiles)(0))
  private val chunkKeys: Int = TileCoordinate(x = size.chunkColumns - 1, y = size.chunkRows - 1).morton + 1
  private val entries: Array[mutable.TreeSet[(Int, Long)]] = Array.fill(chunkKeys)(mutable.TreeSet.empty)
  private val factions: Array[mutable.TreeMap[Int, Int]] = Array.fill(chunkKeys)(mutable.TreeMap.empty)
  private val children: mutable.TreeMap[(Long, Int), Long] = mutable.TreeMap.empty
  private val shapes: Vector[Vector[Vector[Option[Placement.Variant]]]] =
    registry.types.map { entityType =>
      entityType.placement.fold(Vector.empty) { placement =>
        placement.variants.indices.toVector.map { variant =>
          Orientation.values.toVector.map { orientation =>
            Option.when(placement.orientations.contains(orientation))(placement.oriented(variant, orientation))
          }
        }
      }
    }

  def place(
    entityType: EntityType,
    origin: TileCoordinate,
    orientation: Orientation,
    variant: Int,
    faction: FactionId
  ): EntityId = {
    val columns = engineColumns(entityType)
    val typeIndex = registry.indexOf(entityType)
    val tiles = free(tilesOf(typeIndex = typeIndex, origin = origin, orientation = orientation, variant = variant))
    create(
      columns = columns,
      typeIndex = typeIndex,
      origin = origin,
      orientation = orientation,
      variant = variant,
      faction = faction,
      tiles = tiles,
      touch = true
    )
  }

  def remove(id: EntityId): Unit =
    chunksOf(unregister(id)).foreach(mapStore.touch)

  def link(child: EntityId, parent: EntityId, slot: Int): Unit = {
    val columns = engineColumns(store.typeOf(child))
    store.set(column = columns.parent, id = child, value = parent)
    store.set(column = columns.slot, id = child, value = slot)
    attach(child = child, parent = parent, slot = slot)
  }

  def unlink(child: EntityId): Unit = {
    val placed = placementOf(child)
    detach(placed.parent, placed.slot)
    link(child = child, parent = EntityId.Empty, slot = 0)
  }

  def childrenOf(parent: EntityId): Vector[EntityId] =
    children.range((parent.value, Int.MinValue), (parent.value + 1L, Int.MinValue)).values.map(EntityId.fromValue).toVector

  def childAt(parent: EntityId, slot: Int): Option[EntityId] =
    children.get((parent.value, slot)).map(EntityId.fromValue)

  def slotsOf(parent: EntityId): Vector[Placement.Slot] = {
    val placed = placementOf(parent)
    shapeOf(typeIndex = store.typeIndexOf(parent), orientation = placed.orientation, variant = placed.variant).slots
  }

  def fitsSlot(child: EntityId, parent: EntityId, slot: Int): Boolean = {
    val origin = placementOf(child).origin
    val parentOrigin = placementOf(parent).origin
    slotsOf(parent).lift(slot).exists { found =>
      parentOrigin.x + found.offset.dx == origin.x && parentOrigin.y + found.offset.dy == origin.y &&
      found.types.contains(store.typeOf(child).name)
    }
  }

  def reshape(
    initiator: EntityId,
    variant: Int,
    absorbed: Vector[EntityId],
    parts: Vector[(TileCoordinate, Int)]
  ): Option[Vector[EntityId]] = {
    val typeIndex = store.typeIndexOf(initiator)
    val columns = engineColumns(registry.types(typeIndex))
    val placed = placementOf(initiator)
    val released = (initiator +: absorbed).map(_.value)
    val requested = (placed.origin, variant) +: parts
    val inside = requested.forall { (origin, requestedVariant) =>
      val footprint = shapeOf(typeIndex = typeIndex, orientation = placed.orientation, variant = requestedVariant).footprint
      origin.x + footprint.width <= size.width && origin.y + footprint.height <= size.height
    }
    Option
      .when(inside)(requested.map { (origin, requestedVariant) =>
        tilesOf(typeIndex = typeIndex, origin = origin, orientation = placed.orientation, variant = requestedVariant)
      })
      .filter { claimed =>
        val tiles = claimed.flatten
        tiles.distinct.size == tiles.size && tiles.forall { tile =>
          val occupant = occupants(index(tile))
          occupant == EntityId.Empty.value || released.contains(occupant)
        }
      }
      .map { claimed =>
        val chunks = (initiator +: absorbed).flatMap(unregister).map(size.chunkIndex) ++ claimed.flatten.map(size.chunkIndex)
        store.set(column = columns.variant, id = initiator, value = variant)
        register(id = initiator, typeIndex = typeIndex, tiles = claimed.head, faction = placed.faction, touch = false)
        val created = parts.zip(claimed.tail).map { case ((origin, partVariant), partTiles) =>
          create(
            columns = columns,
            typeIndex = typeIndex,
            origin = origin,
            orientation = placed.orientation,
            variant = partVariant,
            faction = placed.faction,
            tiles = partTiles,
            touch = false
          )
        }
        chunks.distinct.foreach(mapStore.touch)
        created
      }
  }

  def rebuild(): Unit = {
    val placed = mutable.TreeSet.empty[EntityId]
    registry.types.filter(_.placement.isDefined).foreach(entityType => store.foreach(entityType, space)(placed += _))
    placed.foreach { id =>
      val typeIndex = store.typeIndexOf(id)
      val columns = engineColumns(registry.types(typeIndex))
      val orientation = store.get(columns.orientation, id)
      require(
        orientation >= 0 && orientation < Orientation.values.length,
        s"Entity [${id.value}] has an invalid orientation [$orientation]"
      )
      val faction = FactionId(store.get(columns.faction, id))
      val tiles =
        tilesOf(
          typeIndex = typeIndex,
          origin = TileCoordinate.fromValue(store.get(columns.origin, id)),
          orientation = Orientation.fromOrdinal(orientation),
          variant = store.get(columns.variant, id)
        )
      register(id = id, typeIndex = typeIndex, tiles = free(tiles), faction = faction, touch = false)
    }
  }

  def occupant(tile: TileCoordinate): EntityId =
    EntityId.fromValue(occupants(index(tile)))

  def placementOf(entity: EntityId): Placed = {
    require(store.spaceOf(entity) == space, s"Entity [${entity.value}] is not in space [${space.value}]")
    val typeIndex = store.typeIndexOf(entity)
    val columns = engineColumns(registry.types(typeIndex))
    val origin = TileCoordinate.fromValue(store.get(columns.origin, entity))
    val orientation = Orientation.fromOrdinal(store.get(columns.orientation, entity))
    val variant = store.get(columns.variant, entity)
    val footprint = shapeOf(typeIndex = typeIndex, orientation = orientation, variant = variant).footprint
    Placed(
      origin = origin,
      orientation = orientation,
      variant = variant,
      faction = FactionId(store.get(columns.faction, entity)),
      area = TileRectangle(origin = origin, width = footprint.width, height = footprint.height),
      parent = store.get(columns.parent, entity),
      slot = store.get(columns.slot, entity)
    )
  }

  def footprintOf(entity: EntityId): Vector[TileCoordinate] = {
    val placed = placementOf(entity)
    tilesOf(
      typeIndex = store.typeIndexOf(entity),
      origin = placed.origin,
      orientation = placed.orientation,
      variant = placed.variant
    )
  }

  def foreach(entityType: EntityType, area: TileRectangle)(visit: EntityId => Unit): Unit = {
    val typeIndex = registry.indexOf(entityType)
    val found = mutable.TreeSet.empty[Long]
    val chunkColumns =
      (area.origin.x / MapSize.ChunkSize) to (Math.min(area.origin.x + area.width, size.width) - 1) / MapSize.ChunkSize
    val chunkRows =
      (area.origin.y / MapSize.ChunkSize) to (Math.min(area.origin.y + area.height, size.height) - 1) / MapSize.ChunkSize
    for (row <- chunkRows; column <- chunkColumns) {
      entries(TileCoordinate(x = column, y = row).morton).range((typeIndex, 0L), (typeIndex + 1, 0L)).foreach { (_, key) =>
        if (!found.contains(key) && overlaps(id = idOf(key), typeIndex = typeIndex, area = area)) found += key
      }
    }
    found.foreach(key => visit(idOf(key)))
  }

  def factionCount(chunk: Int, faction: FactionId): Int = {
    require(chunk >= 0 && chunk < size.chunkCount, s"Chunk must be in [0, ${size.chunkCount}) but [$chunk] provided")
    factions(keyOf(chunk)).getOrElse(faction.value, 0)
  }

  def effect(effect: AreaEffect, tile: TileCoordinate): Int =
    sums(effects.indexOf(effect))(index(tile))

  def caches: SimulationCaches.Space =
    SimulationCaches.Space(
      space = space,
      occupants = MapContent.rowMajor(size).map(occupant),
      index = (0 until size.chunkCount).toVector.flatMap { chunk =>
        entries(keyOf(chunk)).toVector.map((typeIndex, key) => (chunk, registry.types(typeIndex).name, idOf(key)))
      },
      factions = (0 until size.chunkCount).toVector.flatMap { chunk =>
        factions(keyOf(chunk)).toVector.map((faction, count) => (chunk, FactionId(faction), count))
      },
      effects = sums.map(sum => MapContent.rowMajor(size).map(tile => sum(index(tile)))),
      children = children.toVector.map { case ((parent, slot), child) =>
        (EntityId.fromValue(parent), slot, EntityId.fromValue(child))
      }
    )

  private def create(
    columns: EntityType.EngineColumns,
    typeIndex: Int,
    origin: TileCoordinate,
    orientation: Orientation,
    variant: Int,
    faction: FactionId,
    tiles: Vector[TileCoordinate],
    touch: Boolean
  ): EntityId = {
    val id = store.spawn(registry.types(typeIndex), space)
    store.set(column = columns.origin, id = id, value = origin.value)
    store.set(column = columns.orientation, id = id, value = orientation.ordinal)
    store.set(column = columns.variant, id = id, value = variant)
    store.set(column = columns.faction, id = id, value = faction.value)
    register(id = id, typeIndex = typeIndex, tiles = tiles, faction = faction, touch = touch)
    id
  }

  private def unregister(id: EntityId): Vector[TileCoordinate] = {
    val typeIndex = store.typeIndexOf(id)
    val placed = placementOf(id)
    val tiles =
      tilesOf(typeIndex = typeIndex, origin = placed.origin, orientation = placed.orientation, variant = placed.variant)
    project(typeIndex, tiles)(Math.subtractExact)
    detach(placed.parent, placed.slot)
    tiles.foreach(tile => occupants(index(tile)) = EntityId.Empty.value)
    chunksOf(tiles).foreach { chunk =>
      val key = keyOf(chunk)
      entries(key) -= ((typeIndex, sortKey(id)))
      if (!placed.faction.isEmpty) {
        val remaining = factions(key)(placed.faction.value) - 1
        if (remaining == 0) factions(key) -= placed.faction.value else factions(key)(placed.faction.value) = remaining
      }
    }
    tiles
  }

  private def attach(child: EntityId, parent: EntityId, slot: Int): Unit =
    if (!parent.isEmpty) {
      require(
        !children.contains((parent.value, slot)),
        s"Slot [$slot] of entity [${parent.value}] already holds entity [${children.get((parent.value, slot)).mkString}]"
      )
      children((parent.value, slot)) = child.value
    }

  private def detach(parent: EntityId, slot: Int): Unit =
    children -= ((parent.value, slot))

  private def register(id: EntityId, typeIndex: Int, tiles: Vector[TileCoordinate], faction: FactionId, touch: Boolean): Unit = {
    val columns = engineColumns(registry.types(typeIndex))
    attach(child = id, parent = store.get(columns.parent, id), slot = store.get(columns.slot, id))
    project(typeIndex, tiles)(Math.addExact)
    tiles.foreach(tile => occupants(index(tile)) = id.value)
    chunksOf(tiles).foreach { chunk =>
      val key = keyOf(chunk)
      entries(key) += ((typeIndex, sortKey(id)))
      if (!faction.isEmpty) factions(key)(faction.value) = factions(key).getOrElse(faction.value, 0) + 1
      if (touch) mapStore.touch(chunk)
    }
  }

  private def project(typeIndex: Int, tiles: Vector[TileCoordinate])(combine: (Int, Int) => Int): Unit =
    effects.contributions(typeIndex).foreach { (position, parameters) =>
      val areaEffect = effects.effects(position)
      val range = areaEffect.range
      val sum = sums(position)
      for {
        y <- Math.max(0, tiles.map(_.y).min - range) to Math.min(size.height - 1, tiles.map(_.y).max + range)
        x <- Math.max(0, tiles.map(_.x).min - range) to Math.min(size.width - 1, tiles.map(_.x).max + range)
      } {
        val tile = TileCoordinate(x = x, y = y)
        val distance = tiles.map(areaEffect.distance.between(_, tile)).min
        sum(index(tile)) = combine(sum(index(tile)), areaEffect.falloff(parameters, distance))
      }
    }

  private def tilesOf(typeIndex: Int, origin: TileCoordinate, orientation: Orientation, variant: Int): Vector[TileCoordinate] = {
    val footprint = shapeOf(typeIndex = typeIndex, orientation = orientation, variant = variant).footprint
    footprint.offsets.map(offset => TileCoordinate(x = origin.x + offset.dx, y = origin.y + offset.dy))
  }

  private def free(tiles: Vector[TileCoordinate]): Vector[TileCoordinate] = {
    val occupied = tiles.filter(tile => occupants(index(tile)) != EntityId.Empty.value)
    require(occupied.isEmpty, s"Tiles [${occupied.map(tile => s"${tile.x}, ${tile.y}").mkString("; ")}] are occupied")
    tiles
  }

  private def shapeOf(typeIndex: Int, orientation: Orientation, variant: Int): Placement.Variant = {
    val variants = shapes(typeIndex)
    require(variant >= 0 && variant < variants.size, s"Variant must be in [0, ${variants.size}) but [$variant] provided")
    variants(variant)(orientation.ordinal) match {
      case Some(shape) => shape
      case None        => throw IllegalArgumentException(s"Orientation [$orientation] is not allowed")
    }
  }

  private def overlaps(id: EntityId, typeIndex: Int, area: TileRectangle): Boolean = {
    val placed = placementOf(id)
    val footprint = shapeOf(typeIndex = typeIndex, orientation = placed.orientation, variant = placed.variant).footprint
    placed.area.intersects(area) && footprint.offsets.exists { offset =>
      area.contains(TileCoordinate(x = placed.origin.x + offset.dx, y = placed.origin.y + offset.dy))
    }
  }

  private def engineColumns(entityType: EntityType): EntityType.EngineColumns =
    entityType.engineColumns match {
      case Some(columns) => columns
      case None          => throw IllegalArgumentException(s"Entity type [${entityType.name}] is not placeable")
    }

  private def chunksOf(tiles: Vector[TileCoordinate]): Vector[Int] =
    tiles.map(size.chunkIndex).distinct

  private def keyOf(chunk: Int): Int =
    TileCoordinate(x = chunk % size.chunkColumns, y = chunk / size.chunkColumns).morton

  private def index(tile: TileCoordinate): Int =
    MapStore.indexOf(size, tile)

  private def sortKey(id: EntityId): Long =
    (id.index.toLong << 32) | id.generation.toLong

  private def idOf(key: Long): EntityId =
    EntityId(index = (key >>> 32).toInt, generation = key.toInt)
}
