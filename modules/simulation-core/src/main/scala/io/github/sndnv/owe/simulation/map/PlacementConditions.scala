package io.github.sndnv.owe.simulation.map

import io.github.sndnv.owe.api.core.Fixed
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.map.MapSize
import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.api.map.TileLayer
import io.github.sndnv.owe.api.map.TileRectangle
import io.github.sndnv.owe.api.placement.Candidate
import io.github.sndnv.owe.api.placement.Condition
import io.github.sndnv.owe.api.placement.Placement
import io.github.sndnv.owe.api.placement.PlacementCondition
import io.github.sndnv.owe.api.system.SystemView
import io.github.sndnv.owe.simulation.store.EntityTypeRegistry

import scala.collection.immutable.SortedMap
import scala.collection.mutable

final class PlacementConditions(
  registry: EntityTypeRegistry,
  layers: LayerRegistry,
  placementConditions: Seq[PlacementCondition]
) {
  private val names = placementConditions.map(_.name)

  require(names.forall(_.nonEmpty), "Placement condition names must not be empty")
  require(
    names.diff(names.distinct).isEmpty,
    s"Duplicate placement condition names found: [${names.diff(names.distinct).mkString(", ")}]"
  )

  private val byName: SortedMap[String, PlacementCondition] =
    SortedMap.from(placementConditions.map(custom => custom.name -> custom))

  registry.types.foreach(_.placement.foreach(placement => validate(condition = placement.conditions, placement = placement)))

  val hasCustom: Boolean = byName.nonEmpty

  def check(tiles: SpaceTiles, view: SystemView, candidate: Candidate, planned: PlannedPlacements): Option[String] = {
    val placement = placementOf(candidate)
    evaluate(
      condition = PlacementConditions.EngineChecks,
      tiles = tiles,
      view = view,
      candidate = candidate,
      placement = placement,
      planned = planned
    ).orElse(
      evaluate(
        condition = placement.conditions,
        tiles = tiles,
        view = view,
        candidate = candidate,
        placement = placement,
        planned = planned
      )
    )
  }

  def checkEngine(tiles: SpaceTiles, view: SystemView, candidate: Candidate, planned: PlannedPlacements): Option[String] =
    evaluate(
      condition = PlacementConditions.EngineChecks,
      tiles = tiles,
      view = view,
      candidate = candidate,
      placement = placementOf(candidate),
      planned = planned
    )

  private def placementOf(candidate: Candidate): Placement = {
    val placement = candidate.entityType.placement match {
      case Some(found) => found
      case None        => throw IllegalArgumentException(s"Entity type [${candidate.entityType.name}] is not placeable")
    }
    registry.indexOf(candidate.entityType): Unit
    placement.oriented(candidate.variant, candidate.orientation): Unit
    placement
  }

  private def evaluate(
    condition: Condition,
    tiles: SpaceTiles,
    view: SystemView,
    candidate: Candidate,
    placement: Placement,
    planned: PlannedPlacements
  ): Option[String] = {
    def failed(passes: Boolean): Option[String] = Option.when(!passes)(condition.label)
    condition match {
      case Condition.InBounds(selection, _) =>
        failed(selected(selection = selection, candidate = candidate, placement = placement).forall(inside(tiles, _)))
      case Condition.Free(selection, _) =>
        val positions = selected(selection = selection, candidate = candidate, placement = placement)
        failed(
          onMap(tiles, positions).exists(_.forall(tiles.occupant(_) == EntityId.Empty)) && !positions.exists(planned.contains)
        )
      case Condition.Flat(tolerance, selection, _) =>
        failed(onMap(tiles, selected(selection = selection, candidate = candidate, placement = placement)).exists { found =>
          val heights = found.map(tiles.mapStore.height)
          heights.isEmpty || heights.max - heights.min <= tolerance
        })
      case Condition.Height(min, max, selection, _) =>
        failed(
          onMap(tiles, selected(selection = selection, candidate = candidate, placement = placement))
            .exists(_.map(tiles.mapStore.height).forall(height => height >= min && height <= max))
        )
      case Condition.Layer(name, comparison, value, quantifier, selection, _) =>
        val layer = layerOf(name)
        val expected = expectedValue(layer = layer, comparison = comparison, value = value)
        val positions = selected(selection = selection, candidate = candidate, placement = placement)
        val matching =
          positions
            .filter(inside(tiles, _))
            .map(tileOf)
            .map(tile => rawValue(tiles = tiles, layer = layer, tile = tile))
            .map(actual => compare(actual = actual, comparison = comparison, expected = expected))
        failed(quantifier match {
          case Condition.Quantifier.EveryTile => matching.size == positions.size && matching.forall(identity)
          case Condition.Quantifier.AnyTile   => matching.exists(identity)
        })
      case Condition.Near(types, distance, selection, _) =>
        val positions = selected(selection = selection, candidate = candidate, placement = placement)
        failed(
          near(tiles = tiles, types = types, distance = distance, positions = positions) ||
            planned.near(types = types, distance = distance, around = positions)
        )
      case Condition.Attached(_) =>
        val access = selected(selection = Condition.Tiles.Access, candidate = candidate, placement = placement)
        failed(
          tiles.attaches(
            candidate = candidate,
            sources =
              if (access.isEmpty) selected(selection = Condition.Tiles.Footprint, candidate = candidate, placement = placement)
              else access,
            planned = planned.candidates
          )
        )
      case Condition.Custom(name, _) =>
        failed(byName(name).check(view = view, candidate = candidate, planned = planned.candidates))
      case Condition.AllOf(conditions, _) =>
        sorted(conditions).iterator
          .map(inner =>
            evaluate(
              condition = inner,
              tiles = tiles,
              view = view,
              candidate = candidate,
              placement = placement,
              planned = planned
            )
          )
          .collectFirst { case Some(label) => label }
      case Condition.AnyOf(conditions, _) =>
        failed(
          sorted(conditions).exists(inner =>
            evaluate(
              condition = inner,
              tiles = tiles,
              view = view,
              candidate = candidate,
              placement = placement,
              planned = planned
            ).isEmpty
          )
        )
      case Condition.Not(inner, _) =>
        failed(
          evaluate(
            condition = inner,
            tiles = tiles,
            view = view,
            candidate = candidate,
            placement = placement,
            planned = planned
          ).isDefined
        )
    }
  }

  private def selected(selection: Condition.Tiles, candidate: Candidate, placement: Placement): Vector[(Int, Int)] = {
    val oriented = placement.oriented(candidate.variant, candidate.orientation)
    val origin = candidate.origin
    selection match {
      case Condition.Tiles.Footprint        => PlannedPlacements.positionsAt(origin, oriented.footprint.offsets)
      case Condition.Tiles.Access           => PlannedPlacements.positionsAt(origin, oriented.access)
      case Condition.Tiles.Offsets(offsets) =>
        val canonical = placement.variants(candidate.variant).footprint
        PlannedPlacements.positionsAt(
          origin,
          offsets.map(offset =>
            candidate.orientation.transform(offset = offset, width = canonical.width, height = canonical.height)
          )
        )
    }
  }

  private def near(tiles: SpaceTiles, types: Vector[String], distance: Int, positions: Vector[(Int, Int)]): Boolean = {
    val size = tiles.mapStore.size
    lazy val left = Math.max(0, positions.map(_._1).min - distance)
    lazy val top = Math.max(0, positions.map(_._2).min - distance)
    lazy val right = Math.min(size.width, positions.map(_._1).max + distance + 1)
    lazy val bottom = Math.min(size.height, positions.map(_._2).max + distance + 1)
    positions.nonEmpty && left < right && top < bottom && {
      val area = TileRectangle(origin = TileCoordinate(x = left, y = top), width = right - left, height = bottom - top)
      val found = mutable.ListBuffer.empty[EntityId]
      types.foreach(name => tiles.foreach(registry.byName(name), area)(found += _))
      found.exists { id =>
        tiles.footprintOf(id).exists { tile =>
          positions.exists(PlannedPlacements.chebyshev(_, (tile.x, tile.y)) <= distance)
        }
      }
    }
  }

  private def onMap(tiles: SpaceTiles, positions: Vector[(Int, Int)]): Option[Vector[TileCoordinate]] =
    Option.when(positions.forall(inside(tiles, _)))(positions.map(tileOf))

  private def inside(tiles: SpaceTiles, position: (Int, Int)): Boolean =
    position._1 >= 0 && position._1 < tiles.mapStore.size.width && position._2 >= 0 && position._2 < tiles.mapStore.size.height

  private def tileOf(position: (Int, Int)): TileCoordinate =
    TileCoordinate(x = position._1, y = position._2)

  private def sorted(conditions: Vector[Condition]): Vector[Condition] =
    conditions.sortBy(costOf(_).ordinal)

  private def costOf(condition: Condition): Condition.Cost =
    condition match {
      case _: Condition.InBounds                     => Condition.Cost.Constant
      case _: Condition.Free | _: Condition.Flat     => Condition.Cost.Tiles
      case _: Condition.Height | _: Condition.Layer  => Condition.Cost.Tiles
      case _: Condition.Near | _: Condition.Attached => Condition.Cost.Search
      case Condition.Custom(name, _)                 => byName(name).cost
      case Condition.AllOf(conditions, _)            => maxCost(conditions)
      case Condition.AnyOf(conditions, _)            => maxCost(conditions)
      case Condition.Not(inner, _)                   => costOf(inner)
    }

  private def maxCost(conditions: Vector[Condition]): Condition.Cost =
    conditions.map(costOf).maxByOption(_.ordinal).getOrElse(Condition.Cost.Constant)

  private def layerOf(name: String): TileLayer =
    layers.layers.find(_.name == name) match {
      case Some(layer) => layer
      case None        => throw IllegalArgumentException(s"Tile layer [$name] is not registered")
    }

  private def rawValue(tiles: SpaceTiles, layer: TileLayer, tile: TileCoordinate): Long =
    layer match {
      case layer: TileLayer.OfInt      => tiles.mapStore.get(layer, tile).toLong
      case layer: TileLayer.OfFixed    => tiles.mapStore.get(layer, tile).raw.toLong
      case layer: TileLayer.OfLong     => tiles.mapStore.get(layer, tile)
      case layer: TileLayer.OfTick     => tiles.mapStore.get(layer, tile).value
      case layer: TileLayer.OfEntityId => tiles.mapStore.get(layer, tile).value
      case layer: TileLayer.OfBoolean  => if (tiles.mapStore.get(layer, tile)) 1L else 0L
    }

  private def expectedValue(layer: TileLayer, comparison: Condition.Comparison, value: String): Long = {
    def integer: Long = value.toLongOption.getOrElse(
      throw IllegalArgumentException(s"Layer [${layer.name}] needs an integer but [$value] provided")
    )
    def equality(): Unit =
      require(
        comparison == Condition.Comparison.Equal || comparison == Condition.Comparison.NotEqual,
        s"Layer [${layer.name}] only supports [=] and [!=] but [$comparison] provided"
      )
    layer match {
      case _: TileLayer.OfInt   => Math.toIntExact(integer).toLong
      case _: TileLayer.OfFixed => Fixed.parse(value).raw.toLong
      case _: TileLayer.OfLong  => integer
      case _: TileLayer.OfTick  =>
        require(integer >= 0L, s"Layer [${layer.name}] needs a tick but [$value] provided")
        integer
      case _: TileLayer.OfEntityId =>
        equality()
        require(value == "empty", s"Layer [${layer.name}] can only be compared with [empty] but [$value] provided")
        EntityId.Empty.value
      case _: TileLayer.OfBoolean =>
        equality()
        value.toBooleanOption
          .map(if (_) 1L else 0L)
          .getOrElse(throw IllegalArgumentException(s"Layer [${layer.name}] needs a boolean but [$value] provided"))
    }
  }

  private def compare(actual: Long, comparison: Condition.Comparison, expected: Long): Boolean =
    comparison match {
      case Condition.Comparison.Equal          => actual == expected
      case Condition.Comparison.NotEqual       => actual != expected
      case Condition.Comparison.Less           => actual < expected
      case Condition.Comparison.LessOrEqual    => actual <= expected
      case Condition.Comparison.Greater        => actual > expected
      case Condition.Comparison.GreaterOrEqual => actual >= expected
    }

  private def validate(condition: Condition, placement: Placement): Unit =
    condition match {
      case Condition.InBounds(selection, _)        => validate(selection)
      case Condition.Free(selection, _)            => validate(selection)
      case Condition.Flat(tolerance, selection, _) =>
        require(tolerance >= 0, s"Flatness tolerance must not be negative but [$tolerance] provided")
        validate(selection)
      case Condition.Height(min, max, selection, _) =>
        require(min <= max, s"Height range [$min, $max] is empty")
        validate(selection)
      case Condition.Layer(name, comparison, value, _, selection, _) =>
        expectedValue(layer = layerOf(name), comparison = comparison, value = value): Unit
        validate(selection)
      case Condition.Near(types, distance, selection, _) =>
        require(types.nonEmpty, "Near conditions need at least one entity type")
        types.foreach(name => require(registry.byName.contains(name), s"Entity type [$name] is not registered"))
        require(
          distance >= 0 && distance <= MapSize.MaxDimension,
          s"Near distance must be in [0, ${MapSize.MaxDimension}] but [$distance] provided"
        )
        validate(selection)
      case Condition.Attached(label) =>
        require(placement.attachment.isDefined, s"Condition [$label] needs a placement with an attachment")
      case Condition.Custom(name, _) =>
        require(byName.contains(name), s"Placement condition [$name] is not registered")
      case Condition.AllOf(conditions, _) => conditions.foreach(validate(_, placement))
      case Condition.AnyOf(conditions, _) =>
        require(conditions.nonEmpty, "Any conditions need at least one condition")
        conditions.foreach(validate(_, placement))
      case Condition.Not(inner, _) => validate(inner, placement)
    }

  private def validate(selection: Condition.Tiles): Unit =
    selection match {
      case Condition.Tiles.Offsets(offsets) => require(offsets.nonEmpty, "Condition offsets must not be empty")
      case _                                => ()
    }
}

object PlacementConditions {
  val EngineChecks: Condition = Condition.AllOf(Vector(Condition.InBounds(), Condition.Free()))
}
