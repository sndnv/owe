package io.github.sndnv.owe.simulation.map

import io.github.sndnv.owe.api.core.FactionId
import io.github.sndnv.owe.api.core.SpaceId
import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.effect.AreaEffect
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.entity.EntityType
import io.github.sndnv.owe.api.map.MapSize
import io.github.sndnv.owe.api.map.Orientation
import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.api.map.TileLayer
import io.github.sndnv.owe.api.map.TileRectangle
import io.github.sndnv.owe.api.movement.Goal
import io.github.sndnv.owe.api.movement.Hub
import io.github.sndnv.owe.api.movement.Location
import io.github.sndnv.owe.api.movement.Movement
import io.github.sndnv.owe.api.movement.MovementStatus
import io.github.sndnv.owe.api.movement.NetworkId
import io.github.sndnv.owe.api.movement.Position
import io.github.sndnv.owe.api.movement.Roaming
import io.github.sndnv.owe.api.movement.Segment
import io.github.sndnv.owe.api.placement.Candidate
import io.github.sndnv.owe.api.placement.Placed
import io.github.sndnv.owe.api.placement.Placement
import io.github.sndnv.owe.simulation.SimulationCaches
import io.github.sndnv.owe.simulation.SimulationState
import io.github.sndnv.owe.simulation.movement.FlowField
import io.github.sndnv.owe.simulation.movement.FlowFields
import io.github.sndnv.owe.simulation.movement.Hubs
import io.github.sndnv.owe.simulation.movement.Motion
import io.github.sndnv.owe.simulation.movement.MovementRegistry
import io.github.sndnv.owe.simulation.movement.MovementTable
import io.github.sndnv.owe.simulation.movement.MovementTiles
import io.github.sndnv.owe.simulation.movement.Networks
import io.github.sndnv.owe.simulation.movement.PathSearch
import io.github.sndnv.owe.simulation.store.EntityStore
import io.github.sndnv.owe.simulation.store.EntityTypeRegistry

import scala.collection.immutable.SortedMap
import scala.collection.immutable.SortedSet
import scala.collection.mutable

final class SpaceTiles(
  val mapStore: MapStore,
  store: EntityStore,
  registry: EntityTypeRegistry,
  effects: EffectRegistry,
  movement: MovementRegistry,
  space: SpaceId,
  seed: Long
) {
  private val size = mapStore.size
  private val movementTiles: MovementTiles = MovementTiles(mapStore = mapStore, registry = movement)
  private val networks: Networks = Networks(
    size = size,
    registry = movement,
    tiles = movementTiles,
    sourcesOf = sourcesOf,
    nearby = (typeIndex, area) => {
      val found = Vector.newBuilder[EntityId]
      foreach(registry.types(typeIndex), area)(found += _)
      found.result()
    }
  )
  private val pathSearch: PathSearch =
    PathSearch(size = size, registry = movement, tiles = movementTiles, graphOf = networks.graphOf)
  private val hubs: Hubs = Hubs(
    size = size,
    registry = movement,
    tiles = movementTiles,
    graphOf = networks.graphOf,
    attachmentsOf = networks.attachmentsOf
  )
  private val flowFields: FlowFields =
    FlowFields(size = size, registry = movement, tiles = movementTiles, gridOf = pathSearch.gridOf)
  private val motion: Motion = Motion(size = size, registry = movement, tiles = movementTiles, seed = seed)
  private val walkers: MovementTable =
    MovementTable(chunks = size.chunkCount, chunkOf = step => size.chunkIndex(motion.tileAt(step)))
  private val reclassified: mutable.TreeSet[Int] = mutable.TreeSet.empty
  private var moved: Long = 0L
  private var trails: SortedMap[EntityId, Vector[Int]] = SortedMap.empty
  private var replans: Vector[EntityId] = Vector.empty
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
    val id = create(
      columns = columns,
      typeIndex = typeIndex,
      origin = origin,
      orientation = orientation,
      variant = variant,
      faction = faction,
      tiles = tiles,
      touch = true
    )
    refreshMovement(tiles)
    networks.placed(id = id, typeIndex = typeIndex)
    id
  }

  def remove(id: EntityId): Unit = {
    val tiles = unregister(id)
    chunksOf(tiles).foreach(mapStore.touch)
    refreshMovement(tiles)
    networks.removed(id = id, typeIndex = store.typeIndexOf(id))
    hubs.removeEntity(id)
  }

  def setHeight(tile: TileCoordinate, value: Int): Unit =
    if (mapStore.height(tile) != value) {
      mapStore.setHeight(tile, value)
      movementTiles.heightChanged(tile)
      hubs.invalidate(networks.keysAt(tile))
      flowFields.invalidate(layers = movement.layers.indices.toVector, chunk = size.chunkIndex(tile))
    }

  def set(layer: TileLayer.OfInt, tile: TileCoordinate, value: Int): Unit =
    if (movementTiles.isTerrain(layer)) {
      movementTiles.checkTerrain(layer = layer, tile = tile, value = value)
      mapStore.set(layer = layer, tile = tile, value = value)
      refreshMovement(Vector(tile))
    } else mapStore.set(layer = layer, tile = tile, value = value)

  def movementState: Option[SimulationState.SpaceMovement] =
    Option.when(movement.layers.nonEmpty)(
      SimulationState.SpaceMovement(
        layers = movementTiles.state,
        entries = walkers.state,
        hubs = hubs.state.map { key =>
          Hub(
            entity = key.entity,
            layer = movement.layers(key.layer).name,
            profile = movement.profiles(key.profile).name,
            direction = key.direction
          )
        }
      )
    )

  def restoreMovement(state: Option[SimulationState.SpaceMovement], tick: Tick): Unit = {
    moved = tick.value - 1L
    reclassified.clear()
    flowFields.clear()
    (movement.layers.nonEmpty, state) match {
      case (true, Some(stored)) =>
        movementTiles.restore(stored.layers)
        val mobile = mutable.TreeSet.empty[EntityId]
        registry.types.filter(_.movement.isDefined).foreach(entityType => store.foreach(entityType, space)(mobile += _))
        require(
          stored.entries.map(_.entity) == mobile.toVector,
          s"Movement entries of space [${space.value}] must list its mobile entities [${mobile.map(_.value).mkString(", ")}] in increasing order but [${stored.entries.map(_.entity.value).mkString(", ")}] provided"
        )
        stored.entries.foreach(checkEntry)
        val held = stored.entries.filter(_.held).map(entry => entry.path(entry.step + 1))
        require(
          held.distinct.size == held.size,
          s"Movement entries of space [${space.value}] must not hold a tile more than once"
        )
        walkers.restore(stored.entries)
        val keys = stored.hubs.map(checkHub)
        require(
          keys.distinct.sorted == keys,
          s"Hubs of space [${space.value}] must be distinct and in increasing order but [${stored.hubs.mkString(", ")}] provided"
        )
        hubs.restore(keys)
      case (false, None) => ()
      case (true, None)  =>
        throw IllegalArgumentException(s"Space [${space.value}] has movement layers but no movement state")
      case (false, Some(_)) =>
        throw IllegalArgumentException(s"Space [${space.value}] has movement state but the module declares no movement layers")
    }
  }

  def refreshNetworks(): Vector[EntityId] = {
    val refreshed = networks.refresh()
    hubs.invalidate(refreshed.rebuilt)
    refreshed.notified
  }

  def refreshWalkers(): Vector[EntityId] = {
    val lost = walkers.locatedAt(reclassified).filter { walker =>
      val entry = walkers.entryOf(walker)
      val layer = motion.layerAt(entry.location)
      movementTiles.weightAt(
        layer = layer,
        costs = motion.costsOf(profile = profileOf(entry), layer = layer, roam = entry.roam),
        tile = motion.tileAt(entry.location)
      ) == 0
    }
    lost.foreach(walkers.lose)
    reclassified.clear()
    lost
  }

  def attachmentsOf(entity: EntityId): Vector[TileCoordinate] = {
    requireHere(entity)
    networks.attachmentsOf(entity)
  }

  def networkOf(entity: EntityId): NetworkId = {
    requireHere(entity)
    networks.networkOf(entity)
  }

  def foreach(entityType: EntityType, area: TileRectangle, network: NetworkId)(visit: EntityId => Unit): Unit = {
    movement.reachOf(registry.indexOf(entityType)): Unit
    foreach(entityType, area)(id => if (networks.networkOf(id) == network) visit(id))
  }

  def search(layer: String, profile: String, from: TileCoordinate, goal: Goal): PathSearch.Result = {
    requireInside(from)
    searchFrom(layer = movement.layerIndex(layer), profile = movement.profileIndex(profile), from = from, goal = goal)
  }

  def locate(entity: EntityId, layer: String, tile: TileCoordinate): Unit = {
    movement.profileOf(store.typeIndexOf(entity)): Unit
    requireInside(tile)
    walkers.locate(entity = entity, location = motion.stepOf(layer = movement.layerIndex(layer), tile = tile))
  }

  def isLocated(entity: EntityId): Boolean =
    walkers.contains(entity)

  def checkRoute(walker: EntityId, goal: Goal, shared: Boolean): Unit = {
    val entry = walkers.entryOf(walker)
    goal match {
      case Goal.ToTile(layer, tile) =>
        movement.layerIndex(layer): Unit
        requireInside(tile)
      case Goal.ToEntity(entity)      => requireGoal(entity)
      case Goal.BestOf(candidates, _) => candidates.foreach(requireGoal)
    }
    require(
      !shared || isShareable(location = entry.location, goal = goal),
      s"Walker [${walker.value}] can only share routes to tiles of the grid layer it stands on but [$goal] provided"
    )
  }

  def route(walker: EntityId, goal: Goal, priority: Int, shared: Boolean, tick: Tick): Unit =
    walkers.request(entity = walker, goal = goal, priority = priority, shared = shared, tick = tick)

  def checkRoam(walker: EntityId, roaming: Roaming, home: EntityId): Unit = {
    val entry = walkers.entryOf(walker)
    val layer = movement.layerIndex(roaming.layer)
    require(
      movement.networkLayers.contains(layer) && motion.layerAt(entry.location) == layer,
      s"Walker [${walker.value}] can only roam on the network layer it stands on but [${roaming.layer}] provided"
    )
    maskOf(layer = layer, classes = roaming.blockedBy ++ roaming.extraWalkable): Unit
    requireGoal(home)
  }

  def roam(walker: EntityId, roaming: Roaming, home: EntityId, priority: Int, tick: Tick): Boolean = {
    val entry = walkers.entryOf(walker)
    val layer = motion.layerAt(entry.location)
    val walks = entry.walks + 1
    val long = roaming.longWalk match {
      case Roaming.LongWalk.Every(every) => walks % every == 0
      case Roaming.LongWalk.OneIn(oneIn) =>
        motion.randomOf(tick = tick, walker = walker, purpose = Motion.RoamWalk).nextInt(oneIn) == 0
    }
    val started = motion.start(
      entry = entry.copy(
        status = MovementStatus.Roaming,
        goal = Some(Goal.ToEntity(home)),
        shared = false,
        priority = priority,
        requested = tick,
        target = EntityId.Empty,
        progress = 0,
        walks = walks,
        roam = Some(
          SimulationState.Roam(
            remaining = if (long) roaming.longDistance else roaming.shortDistance,
            choice = roaming.junctionChoice,
            blocked = maskOf(layer = layer, classes = roaming.blockedBy),
            extra = maskOf(layer = layer, classes = roaming.extraWalkable)
          )
        ),
        held = false,
        denied = 0
      ),
      profile = profileOf(entry),
      directions = roaming.directions.map(_.ordinal)
    )
    walkers.roam(started)
    started.status == MovementStatus.Failed
  }

  def removeWalker(entity: EntityId): Unit =
    walkers.remove(entity)

  def keyOf(hub: Hub): Hubs.Key =
    Hubs.Key(
      entity = hub.entity,
      layer = movement.layerIndex(hub.layer),
      profile = movement.profileIndex(hub.profile),
      direction = hub.direction
    )

  def checkHub(hub: Hub): Hubs.Key = {
    val key = keyOf(hub)
    require(
      store.isAlive(hub.entity) && store.spaceOf(hub.entity) == space &&
        movement.attachments(store.typeIndexOf(hub.entity)).exists(_.layer == key.layer),
      s"Hub entity [${hub.entity.value}] is not an entity alive in space [${space.value}] that attaches to movement layer [${hub.layer}]"
    )
    require(
      movement.costs(key.profile)(key.layer).lowest > 0 && movement.crossings(key.profile)(key.layer).forall(_ < 0),
      s"Cost profile [${hub.profile}] must use movement layer [${hub.layer}] without transitions to route through hubs on it"
    )
    key
  }

  def declareHub(hub: Hub): Unit =
    hubs.declare(checkHub(hub))

  def removeHub(hub: Hub): Unit =
    hubs.remove(keyOf(hub))

  def hubTrees: Vector[(Hubs.Key, Int)] =
    hubs.cached

  def flowFieldKeys: Vector[FlowFields.Key] =
    flowFields.cached

  def servePaths(budget: Int): Vector[EntityId] = {
    val served = walkers.serve(budget) { entry =>
      entry.goal.flatMap(remaining) match {
        case None       => (entry.copy(status = MovementStatus.GoalLost), 0)
        case Some(goal) =>
          fieldKeyOf(entry).fold(searched(entry = entry, goal = goal))(key => followed(entry, flowFields.fieldOf(key)))
      }
    }
    flowFields.retain(
      walkers.state
        .filter(entry => entry.status == MovementStatus.Waiting || entry.status == MovementStatus.Moving)
        .flatMap(fieldKeyOf)
    )
    served
  }

  def advance(tick: Tick): (Int, Vector[EntityId]) = {
    moved = tick.value
    val advanced = walkers.advance { entry =>
      motion.advance(
        entry = entry,
        profile = profileOf(entry),
        speed = speedOf(entry),
        tick = tick,
        stop = stopOf(entry),
        field = fieldKeyOf(entry).map(flowFields.fieldOf),
        occupies = occupancyOf(entry).isDefined
      )
    }
    trails = SortedMap.from(advanced.filter(_.entered.nonEmpty).map(found => found.entry.entity -> found.entered))
    replans = advanced.collect { case found if found.entry.status == MovementStatus.Waiting => found.entry.entity }
    val woken = advanced.filter { found =>
      MovementTable.Woken.contains(found.entry.status) ||
      found.entered.nonEmpty && movement.stepWakes(store.typeIndexOf(found.entry.entity))
    }
    (advanced.size, woken.map(_.entry.entity))
  }

  def replanned: Vector[EntityId] =
    replans

  def claim(): Vector[EntityId] =
    walkers.claim(walker => movement.occupancies(store.typeIndexOf(walker)).map(_.blockedLimit))

  def checkStamp(walker: EntityId, layer: TileLayer, range: Int): Vector[TileCoordinate] = {
    val entry = walkers.entryOf(walker)
    require(range >= 0, s"Walker [${walker.value}] must stamp within a range of at least 0 but [$range] provided")
    require(mapStore.registry.layers.exists(_ eq layer), s"Tile layer [${layer.name}] is not registered")
    require(!movementTiles.isTerrain(layer), s"Tile layer [${layer.name}] holds movement classes, so it cannot be stamped")
    trails
      .getOrElse(walker, Vector(entry.location))
      .flatMap { step =>
        val area = MapStore.around(size = size, tile = motion.tileAt(step), margin = range)
        for {
          y <- area.origin.y until area.origin.y + area.height
          x <- area.origin.x until area.origin.x + area.width
        } yield TileCoordinate(x = x, y = y)
      }
      .distinct
  }

  def stamp(layer: TileLayer.OfInt, tiles: Vector[TileCoordinate], value: Int): Unit =
    tiles.foreach(tile => mapStore.set(layer = layer, tile = tile, value = Math.max(value, mapStore.get(layer, tile))))

  def stamp(layer: TileLayer.OfLong, tiles: Vector[TileCoordinate], value: Long): Unit =
    tiles.foreach(tile => mapStore.set(layer = layer, tile = tile, value = Math.max(value, mapStore.get(layer, tile))))

  def stamp(layer: TileLayer.OfTick, tiles: Vector[TileCoordinate], value: Tick): Unit =
    tiles.foreach(tile =>
      mapStore.set(layer = layer, tile = tile, value = Tick(Math.max(value.value, mapStore.get(layer, tile).value)))
    )

  def locationOf(entity: EntityId): Location = {
    requireHere(entity)
    motion.locationAt(walkers.entryOf(entity).location)
  }

  def positionOf(entity: EntityId): Position = {
    requireHere(entity)
    val entry = walkers.entryOf(entity)
    motion.positionOf(entry = entry, profile = profileOf(entry))
  }

  def segmentOf(entity: EntityId): Option[Segment] = {
    requireHere(entity)
    val entry = walkers.entryOf(entity)
    motion
      .segmentOf(entry = entry, profile = profileOf(entry), speed = speedOf(entry), moved = moved)
      .filter(_ => entry.held || occupancyOf(entry).isEmpty)
  }

  def statusOf(entity: EntityId): MovementStatus = {
    requireHere(entity)
    walkers.entryOf(entity).status
  }

  def targetOf(entity: EntityId): EntityId = {
    requireHere(entity)
    walkers.entryOf(entity).target
  }

  private def searched(entry: SimulationState.MovementEntry, goal: Goal): (SimulationState.MovementEntry, Int) = {
    val layer = motion.layerAt(entry.location)
    val profile = profileOf(entry)
    val from = motion.tileAt(entry.location)
    val (targets, maxCost) = targetsFor(profile = profile, goal = goal)
    hubs.route(layer = layer, profile = profile, from = from, targets = targets, maxCost = maxCost) { (rest, limit) =>
      pathSearch.search(
        profile = profile,
        from = PathSearch.Step(layer = layer, tile = from),
        targets = rest,
        maxCost = limit
      )
    } match {
      case PathSearch.Result.Found(target, steps, _, expanded) if steps.size == 1 =>
        (entry.copy(status = MovementStatus.Arrived, target = target.getOrElse(EntityId.Empty)), expanded)
      case PathSearch.Result.Found(target, steps, _, expanded) =>
        val path = steps.map(step => motion.stepOf(layer = step.layer, tile = step.tile))
        (
          entry.copy(
            status = MovementStatus.Moving,
            target = target.getOrElse(EntityId.Empty),
            path = path,
            versions = motion.versionsOf(path)
          ),
          expanded
        )
      case PathSearch.Result.NotFound(expanded) =>
        (entry.copy(status = MovementStatus.Failed), expanded)
    }
  }

  private def followed(entry: SimulationState.MovementEntry, field: FlowField): (SimulationState.MovementEntry, Int) = {
    val updated = field.next(motion.tileAt(entry.location)) match {
      case FlowField.Next.Arrived      => entry.copy(status = MovementStatus.Arrived)
      case FlowField.Next.Toward(tile) =>
        val path = Vector(entry.location, motion.stepOf(layer = motion.layerAt(entry.location), tile = tile))
        entry.copy(status = MovementStatus.Moving, path = path, versions = motion.versionsOf(path))
      case FlowField.Next.Unreachable => entry.copy(status = MovementStatus.Failed)
    }
    (updated, 1)
  }

  private def fieldKeyOf(entry: SimulationState.MovementEntry): Option[FlowFields.Key] =
    entry.goal.collect {
      case Goal.ToTile(layer, tile) if entry.shared =>
        FlowFields.Key(layer = movement.layerIndex(layer), profile = profileOf(entry), goal = tile)
    }

  private def isShareable(location: Int, goal: Goal): Boolean =
    goal match {
      case Goal.ToTile(layer, _) =>
        val index = movement.layerIndex(layer)
        index == motion.layerAt(location) && movement.gridLayers.contains(index)
      case _ => false
    }

  private def searchFrom(layer: Int, profile: Int, from: TileCoordinate, goal: Goal): PathSearch.Result = {
    val (targets, maxCost) = targetsFor(profile = profile, goal = goal)
    pathSearch.search(
      profile = profile,
      from = PathSearch.Step(layer = layer, tile = from),
      targets = targets,
      maxCost = maxCost
    )
  }

  private def targetsFor(profile: Int, goal: Goal): (Vector[PathSearch.Target], Long) =
    goal match {
      case Goal.ToTile(goalLayer, tile) =>
        requireInside(tile)
        (
          Vector(PathSearch.Target(step = PathSearch.Step(layer = movement.layerIndex(goalLayer), tile = tile), entity = None)),
          Long.MaxValue
        )
      case Goal.ToEntity(entity)            => (targetsOf(profile, entity), Long.MaxValue)
      case Goal.BestOf(candidates, maxCost) => (candidates.flatMap(targetsOf(profile, _)), maxCost)
    }

  private def remaining(goal: Goal): Option[Goal] =
    goal match {
      case Goal.ToEntity(entity)            => Option.when(store.isAlive(entity))(goal)
      case Goal.BestOf(candidates, maxCost) =>
        val alive = candidates.filter(store.isAlive)
        Option.when(alive.nonEmpty)(Goal.BestOf(candidates = alive, maxCost = maxCost))
      case Goal.ToTile(_, _) => Some(goal)
    }

  private def stopOf(entry: SimulationState.MovementEntry): Option[MovementStatus] =
    if (entry.target.isEmpty) None
    else if (!store.isAlive(entry.target))
      Some(if (entry.goal.flatMap(remaining).isDefined) MovementStatus.Waiting else MovementStatus.GoalLost)
    else
      Option.when(walkers.contains(entry.target) && walkers.entryOf(entry.target).location != entry.path.last)(
        MovementStatus.Waiting
      )

  private def profileOf(entry: SimulationState.MovementEntry): Int =
    movement.profileOf(store.typeIndexOf(entry.entity))

  private def speedOf(entry: SimulationState.MovementEntry): Int =
    movement.speeds(store.typeIndexOf(entry.entity))

  private def occupancyOf(entry: SimulationState.MovementEntry): Option[Movement.Occupancy] =
    movement.occupancies(store.typeIndexOf(entry.entity))

  private def checkEntry(entry: SimulationState.MovementEntry): Unit = {
    val steps = movement.layers.size * motion.tileCount
    require(
      (entry.location +: entry.path).forall(step => step >= 0 && step < steps),
      s"Movement entry of entity [${entry.entity.value}] has steps outside of [0, $steps)"
    )
    require(
      entry.goal.isDefined == (entry.status != MovementStatus.Idle) || entry.status == MovementStatus.RoadLost,
      s"Movement entry of entity [${entry.entity.value}] with status [${entry.status}] must have a goal unless it is idle or lost its road"
    )
    entry.goal.foreach {
      case Goal.ToTile(layer, tile) =>
        movement.layerIndex(layer): Unit
        requireInside(tile)
      case _ => ()
    }
    val entities = entry.goal.toVector.flatMap {
      case Goal.ToEntity(entity)      => Vector(entity)
      case Goal.BestOf(candidates, _) => candidates
      case Goal.ToTile(_, _)          => Vector.empty
    }
    require(
      entities.forall(entity =>
        !store.isAlive(entity) || store.spaceOf(entity) == space &&
          (store.typeOf(entity).placement.isDefined || store.typeOf(entity).movement.isDefined)
      ),
      s"Movement entry of entity [${entry.entity.value}] has a goal entity that is alive but not a placed or mobile entity of space [${space.value}]"
    )
    require(
      (entry.target.isEmpty || entities.contains(entry.target)) &&
        (entry.status != MovementStatus.Moving || entities.isEmpty || !entry.target.isEmpty),
      s"Movement entry of entity [${entry.entity.value}] with status [${entry.status}] has an invalid target"
    )
    require(
      !entry.shared || entry.goal.exists(goal => isShareable(location = entry.location, goal = goal)),
      s"Movement entry of entity [${entry.entity.value}] shares a route that is not to a tile of the grid layer it stands on"
    )
    require(
      entry.walks >= 0 && entry.roam.isDefined == (entry.status == MovementStatus.Roaming) &&
        entry.roam.forall(roam => isRoaming(entry = entry, roam = roam)),
      s"Movement entry of entity [${entry.entity.value}] with status [${entry.status}] has an invalid roaming state"
    )
    val profile = profileOf(entry)
    require(
      if (MovementTable.Walking.contains(entry.status))
        entry.step >= 0 && entry.step < entry.path.size - 1 && entry.path(entry.step) == entry.location &&
        entry.path.lazyZip(entry.path.tail).forall((from, to) => motion.lengthOf(profile = profile, from = from, to = to) >= 0) &&
        (!entry.shared && entry.roam.isEmpty || entry.path.size == 2)
      else entry.path.isEmpty && entry.step == 0,
      s"Movement entry of entity [${entry.entity.value}] with status [${entry.status}] has an invalid path"
    )
    require(
      entry.progress >= 0 && (entry.progress == 0 || MovementTable.Walking.contains(entry.status) &&
        entry.progress < motion.lengthOf(profile = profile, from = entry.location, to = entry.path(entry.step + 1))),
      s"Movement entry of entity [${entry.entity.value}] with status [${entry.status}] has an invalid progress [${entry.progress}]"
    )
    require(
      entry.versions.map(_._1) == motion.keysOf(entry.path) && entry.versions.forall(_._2 >= 0L),
      s"Movement entry of entity [${entry.entity.value}] must have a version for each chunk of its path"
    )
    require(
      !motion.isCurrent(entry) || motion.isValidFrom(entry = entry, profile = profile),
      s"Movement entry of entity [${entry.entity.value}] has a path its profile cannot walk although its versions are current"
    )
    val occupancy = occupancyOf(entry)
    require(
      entry.denied >= 0 && (!entry.held || entry.denied == 0) &&
        (!entry.held && entry.denied == 0 || MovementTable.Walking.contains(entry.status) && occupancy.isDefined) &&
        occupancy.forall(found => entry.denied < found.blockedLimit && (entry.held || entry.progress == 0)),
      s"Movement entry of entity [${entry.entity.value}] with status [${entry.status}] has an invalid claim"
    )
  }

  private def isRoaming(entry: SimulationState.MovementEntry, roam: SimulationState.Roam): Boolean = {
    val layer = motion.layerAt(entry.location)
    val classes = ((1 << movement.layers(layer).classes.size) - 1) << 1
    val homeward = entry.goal match {
      case Some(Goal.ToEntity(_)) => true
      case _                      => false
    }
    movement.networkLayers.contains(layer) && homeward && roam.remaining >= 1 &&
    ((roam.blocked | roam.extra) & ~classes) == 0 && (roam.blocked & roam.extra) == 0
  }

  private def maskOf(layer: Int, classes: Vector[String]): Int =
    classes.foldLeft(0)((mask, name) => mask | (1 << movement.layers(layer).classValue(name)))

  def attaches(candidate: Candidate, sources: Vector[(Int, Int)], planned: Vector[Candidate]): Boolean = {
    val reach = movement.reachOf(registry.indexOf(candidate.entityType))
    val surfaced = SortedSet.from(
      (planned :+ candidate)
        .filter(other => movement.surfaces(registry.indexOf(other.entityType))(reach.layer) != 0)
        .flatMap(PlannedPlacements.positionsOf)
    )
    networks
      .reachable(
        reach = reach,
        sources = sources.filter(inside).map((x, y) => TileCoordinate(x = x, y = y)),
        isNetwork = tile => movementTiles.classAt(reach.layer, tile) != 0 || surfaced.contains((tile.x, tile.y))
      )
      .nonEmpty
  }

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
        val freed = (initiator +: absorbed).flatMap(unregister)
        val chunks = freed.map(size.chunkIndex) ++ claimed.flatten.map(size.chunkIndex)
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
        refreshMovement(freed ++ claimed.flatten)
        networks.moved(id = initiator, typeIndex = typeIndex)
        absorbed.foreach { id =>
          networks.removed(id = id, typeIndex = typeIndex)
          hubs.removeEntity(id)
        }
        created.foreach(id => networks.placed(id = id, typeIndex = typeIndex))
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
      refreshMovement(tiles)
      networks.placed(id = id, typeIndex = typeIndex)
    }
    networks.refresh(): Unit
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
      if (entityType.movement.isDefined)
        walkers.locatedIn(row * size.chunkColumns + column).foreach { id =>
          if (store.typeIndexOf(id) == typeIndex && area.contains(motion.tileAt(walkers.entryOf(id).location)))
            found += sortKey(id)
        }
      else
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
      },
      classes = movement.layers.indices.toVector.map(movementTiles.classesOf),
      passages = movementTiles.passageTiles,
      networks = networks.networks,
      junctions = networks.junctions,
      attachments = networks.attachments,
      members = networks.memberships,
      queue = walkers.queued,
      walkers = walkers.chunked
    )

  private def refreshMovement(tiles: Vector[TileCoordinate]): Unit =
    tiles.distinct.foreach { tile =>
      val occupant = EntityId.fromValue(occupants(index(tile)))
      val changed =
        if (occupant.isEmpty) movementTiles.refresh(tile = tile, surfaceOf = None, transitions = Vector.empty)
        else {
          val typeIndex = store.typeIndexOf(occupant)
          movementTiles.refresh(
            tile = tile,
            surfaceOf = Some(typeIndex),
            transitions = passagesAt(occupant = occupant, typeIndex = typeIndex, tile = tile)
          )
        }
      networks.changed(layers = changed, tile = tile)
      flowFields.invalidate(layers = changed, chunk = size.chunkIndex(tile))
      reclassified ++= changed.map(layer => motion.stepOf(layer = layer, tile = tile))
    }

  private def sourcesOf(id: EntityId): Vector[TileCoordinate] = {
    val placed = placementOf(id)
    val shape = shapeOf(typeIndex = store.typeIndexOf(id), orientation = placed.orientation, variant = placed.variant)
    (if (shape.access.isEmpty) shape.footprint.offsets else shape.access)
      .map(offset => (placed.origin.x + offset.dx, placed.origin.y + offset.dy))
      .filter(inside)
      .map((x, y) => TileCoordinate(x = x, y = y))
  }

  private def inside(position: (Int, Int)): Boolean =
    position._1 >= 0 && position._1 < size.width && position._2 >= 0 && position._2 < size.height

  private def targetsOf(profile: Int, entity: EntityId): Vector[PathSearch.Target] = {
    requireHere(entity)
    val costs = movement.costs(profile)
    if (walkers.contains(entity)) {
      val location = walkers.entryOf(entity).location
      val layer = motion.layerAt(location)
      val tile = motion.tileAt(location)
      Option
        .when(movementTiles.weightAt(layer = layer, costs = costs(layer), tile = tile) > 0)(
          PathSearch.Target(step = PathSearch.Step(layer = layer, tile = tile), entity = Some(entity))
        )
        .toVector
    } else {
      val attached = movement.attachments(store.typeIndexOf(entity)).map(_.layer)
      movement.layers.indices.toVector.flatMap { layer =>
        val goalTiles =
          if (attached.contains(layer)) networks.attachmentsOf(entity)
          else sourcesOf(entity).filter(tile => movementTiles.weightAt(layer = layer, costs = costs(layer), tile = tile) > 0)
        goalTiles.map(tile => PathSearch.Target(step = PathSearch.Step(layer = layer, tile = tile), entity = Some(entity)))
      }
    }
  }

  private def requireInside(tile: TileCoordinate): Unit =
    require(inside((tile.x, tile.y)), s"Tile [${tile.x}, ${tile.y}] is outside of map [${size.width} x ${size.height}]")

  private def requireHere(entity: EntityId): Unit =
    require(store.spaceOf(entity) == space, s"Entity [${entity.value}] is not in space [${space.value}]")

  private def requireGoal(entity: EntityId): Unit =
    require(
      store.isAlive(entity) && store.spaceOf(entity) == space &&
        (store.typeOf(entity).placement.isDefined || walkers.contains(entity)),
      s"Goal entity [${entity.value}] is not a placed or located entity alive in space [${space.value}]"
    )

  private def passagesAt(occupant: EntityId, typeIndex: Int, tile: TileCoordinate): Vector[Int] = {
    val placed = placementOf(occupant)
    shapeOf(typeIndex = typeIndex, orientation = placed.orientation, variant = placed.variant).passages
      .filter(passage => placed.origin.x + passage.offset.dx == tile.x && placed.origin.y + passage.offset.dy == tile.y)
      .map(passage => movement.transitionOf(name = passage.transition, user = s"Entity [${occupant.value}]"))
      .sorted
  }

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
