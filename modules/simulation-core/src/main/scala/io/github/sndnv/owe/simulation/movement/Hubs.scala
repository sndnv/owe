package io.github.sndnv.owe.simulation.movement

import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.map.MapSize
import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.api.movement.Hub

import scala.collection.mutable

final class Hubs(
  size: MapSize,
  registry: MovementRegistry,
  tiles: MovementTiles,
  graphOf: Int => NetworkGraph,
  attachmentsOf: EntityId => Vector[TileCoordinate]
) {
  private val declared: mutable.TreeSet[Hubs.Key] = mutable.TreeSet.empty
  private val leaving: mutable.TreeSet[Hubs.Key] = mutable.TreeSet.empty
  private val trees: mutable.TreeMap[(Hubs.Key, Int), HubTree] = mutable.TreeMap.empty

  def declare(key: Hubs.Key): Unit = {
    declared += key
    if (key.direction == Hub.Direction.From) leaving += key: Unit
  }

  def remove(key: Hubs.Key): Unit = {
    declared -= key
    leaving -= key
    trees.filterInPlace((cached, _) => cached._1 != key): Unit
  }

  def removeEntity(entity: EntityId): Unit = {
    declared.filterInPlace(_.entity != entity)
    leaving.filterInPlace(_.entity != entity)
    trees.filterInPlace((cached, _) => cached._1.entity != entity): Unit
  }

  def invalidate(components: Vector[(Int, Int)]): Unit =
    trees.filterInPlace { (cached, tree) =>
      !components.exists((layer, key) => cached._1.layer == layer && tree.keys.contains(key))
    }: Unit

  def route(layer: Int, profile: Int, from: TileCoordinate, targets: Vector[PathSearch.Target], maxCost: Long)(
    search: (Vector[PathSearch.Target], Long) => PathSearch.Result
  ): PathSearch.Result = {
    val hubbed = targets
      .flatMap(_.entity)
      .distinct
      .filter(entity =>
        declared.contains(Hubs.Key(entity = entity, layer = layer, profile = profile, direction = Hub.Direction.To))
      )
    val rest = targets.filterNot(_.entity.exists(hubbed.contains))
    val viaHubs = hubbed.flatMap { entity =>
      val tree = treeTo(Hubs.Key(entity = entity, layer = layer, profile = profile, direction = Hub.Direction.To))
      tree.reach(from, maxCost).map(found => Hubs.Reached(target = Some(entity), tree = tree, reach = found))
    }
    val limit = viaHubs.map(_.reach.cost).minOption.getOrElse(maxCost)
    val outward = if (rest.isEmpty) None else treeFrom(layer = layer, profile = profile, tile = from)
    val viaOrigin = outward.toVector.flatMap { tree =>
      rest.filter(_.step.layer == layer).flatMap { target =>
        tree
          .reach(target.step.tile, limit)
          .map(found => Hubs.Reached(target = target.entity, tree = tree, reach = found))
      }
    }
    val searched =
      if (rest.isEmpty || outward.isDefined) PathSearch.Result.NotFound(expanded = 0) else search(rest, limit)
    val expanded = hubbed.size + outward.size + searched.expanded
    val nearest = (viaHubs ++ viaOrigin).minByOption(reached => (reached.reach.cost, reached.target)).map { reached =>
      PathSearch.Result.Found(
        target = reached.target,
        steps = reached.tree.routeOf(reached.reach).map(tile => PathSearch.Step(layer = layer, tile = tile)),
        cost = reached.reach.cost,
        expanded = 0
      )
    }
    (Vector(searched).collect { case found: PathSearch.Result.Found => found } ++ nearest)
      .minByOption(found => (found.cost, found.target))
      .fold[PathSearch.Result](PathSearch.Result.NotFound(expanded = expanded))(_.copy(expanded = expanded))
  }

  def state: Vector[Hubs.Key] =
    declared.toVector

  def restore(keys: Vector[Hubs.Key]): Unit = {
    declared.clear()
    leaving.clear()
    trees.clear()
    declared ++= keys
    leaving ++= keys.filter(_.direction == Hub.Direction.From): Unit
  }

  def cached: Vector[(Hubs.Key, Int)] =
    trees.keys.toVector

  private def treeTo(key: Hubs.Key): HubTree = {
    val roots = attachmentsOf(key.entity)
    trees.get((key, Hubs.AllRoots)).filter(_.roots == roots).getOrElse {
      val tree = build(key = key, roots = roots)
      trees((key, Hubs.AllRoots)) = tree
      tree
    }
  }

  private def treeFrom(layer: Int, profile: Int, tile: TileCoordinate): Option[HubTree] =
    leaving
      .find(key => key.layer == layer && key.profile == profile && attachmentsOf(key.entity).contains(tile))
      .map(key => trees.getOrElseUpdate((key, tile.value), build(key = key, roots = Vector(tile))))

  private def build(key: Hubs.Key, roots: Vector[TileCoordinate]): HubTree =
    HubTree(
      size = size,
      graph = graphOf(key.layer),
      tiles = tiles,
      layer = key.layer,
      costs = registry.costs(key.profile)(key.layer),
      direction = key.direction,
      roots = roots
    )
}

object Hubs {
  val AllRoots: Int = -1

  final case class Key(entity: EntityId, layer: Int, profile: Int, direction: Hub.Direction)

  object Key {
    given Ordering[Key] = (first: Key, second: Key) => {
      val byEntity = Ordering[EntityId].compare(first.entity, second.entity)
      val byLayer = Integer.compare(first.layer, second.layer)
      val byProfile = Integer.compare(first.profile, second.profile)
      if (byEntity != 0) byEntity
      else if (byLayer != 0) byLayer
      else if (byProfile != 0) byProfile
      else Integer.compare(first.direction.ordinal, second.direction.ordinal)
    }
  }

  final case class Reached(target: Option[EntityId], tree: HubTree, reach: HubTree.Reach)
}
