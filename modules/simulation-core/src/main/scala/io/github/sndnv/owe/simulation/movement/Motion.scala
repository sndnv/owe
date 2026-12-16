package io.github.sndnv.owe.simulation.movement

import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.map.MapSize
import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.api.movement.Location
import io.github.sndnv.owe.api.movement.Movement
import io.github.sndnv.owe.api.movement.MovementLayer
import io.github.sndnv.owe.api.movement.MovementStatus
import io.github.sndnv.owe.api.movement.Position
import io.github.sndnv.owe.api.movement.Roaming
import io.github.sndnv.owe.api.movement.Segment
import io.github.sndnv.owe.api.random.RandomPurpose
import io.github.sndnv.owe.api.random.RandomStream
import io.github.sndnv.owe.simulation.SimulationState
import io.github.sndnv.owe.simulation.random.PhiloxRandomStream

import scala.annotation.tailrec

final class Motion(size: MapSize, registry: MovementRegistry, tiles: MovementTiles, seed: Long) {
  val tileCount: Int = size.width * size.height

  def stepOf(layer: Int, tile: TileCoordinate): Int =
    layer * tileCount + tile.y * size.width + tile.x

  def layerAt(step: Int): Int =
    step / tileCount

  def tileAt(step: Int): TileCoordinate = {
    val position = step % tileCount
    TileCoordinate(x = position % size.width, y = position / size.width)
  }

  def locationAt(step: Int): Location =
    Location(layer = registry.layers(layerAt(step)).name, tile = tileAt(step))

  def lengthOf(profile: Int, from: Int, to: Int): Int = {
    val start = tileAt(from)
    val end = tileAt(to)
    val columns = Math.abs(end.x - start.x)
    val rows = Math.abs(end.y - start.y)
    if (layerAt(from) != layerAt(to)) {
      if (columns + rows == 0) registry.crossings(profile)(layerAt(from))(layerAt(to)) else -1
    } else if (columns + rows == 1) Movement.Straight
    else if (columns == 1 && rows == 1 && registry.layers(layerAt(from)).kind == MovementLayer.Kind.Grid) Movement.Diagonal
    else -1
  }

  def keysOf(path: Vector[Int]): Vector[Int] =
    (path ++ path.lazyZip(path.drop(1)).flatMap((from, to) => Vector(cornerOf(from, to), cornerOf(to, from))))
      .map(step => layerAt(step) * size.chunkCount + size.chunkIndex(tileAt(step)))
      .distinct
      .sorted

  def versionsOf(path: Vector[Int]): Vector[(Int, Long)] =
    keysOf(path).map(key => key -> versionAt(key))

  def costsOf(profile: Int, layer: Int, roam: Option[SimulationState.Roam]): MovementRegistry.Costs = {
    val costs = registry.costs(profile)(layer)
    roam.fold(costs) { found =>
      costs.copy(weights = costs.weights.zipWithIndex.map { (weight, movementClass) =>
        if (Motion.isIn(mask = found.blocked, movementClass = movementClass)) 0
        else if (Motion.isIn(mask = found.extra, movementClass = movementClass)) Math.max(weight, 1)
        else weight
      })
    }
  }

  def randomOf(tick: Tick, walker: EntityId, purpose: RandomPurpose): RandomStream =
    PhiloxRandomStream(seed = seed, tick = tick, subject = walker.value, stage = Motion.Stage, purpose = purpose)

  def start(entry: SimulationState.MovementEntry, profile: Int, directions: Vector[Int]): SimulationState.MovementEntry = {
    val layer = layerAt(entry.location)
    val costs = costsOf(profile = profile, layer = layer, roam = entry.roam)
    val here = tileAt(entry.location)
    directions
      .flatMap(neighbour(here, _))
      .find(tile => tiles.isStep(layer = layer, costs = costs, from = here, to = tile))
      .fold(halted(entry = entry, status = MovementStatus.Failed))(tile => stepped(entry = entry, tile = tile))
  }

  def advance(
    entry: SimulationState.MovementEntry,
    profile: Int,
    speed: Int,
    tick: Tick,
    stop: Option[MovementStatus],
    field: Option[FlowField],
    occupies: Boolean
  ): Motion.Advanced = {
    lazy val junctions = randomOf(tick = tick, walker = entry.entity, purpose = Motion.RoamJunction)
    if (occupies && !entry.held) Motion.Advanced(entry = entry, entered = Vector.empty)
    else
      walk(
        entry = entry,
        profile = profile,
        tick = tick,
        stop = stop,
        field = field,
        random = () => junctions,
        remaining = entry.progress.toLong + speed,
        entered = Vector.empty,
        occupies = occupies
      )
  }

  def positionOf(entry: SimulationState.MovementEntry, profile: Int): Position = {
    val from = tileAt(entry.location)
    val (to, fraction) =
      if (MovementTable.Walking.contains(entry.status)) {
        val next = entry.path(entry.step + 1)
        val length = lengthOf(profile = profile, from = entry.location, to = next)
        (tileAt(next), entry.progress.toLong * Movement.Straight / Math.max(length, 1))
      } else (from, 0L)
    Position(
      layer = registry.layers(layerAt(entry.location)).name,
      x = from.x * Movement.Straight + Motion.Centre + (to.x - from.x) * fraction.toInt,
      y = from.y * Movement.Straight + Motion.Centre + (to.y - from.y) * fraction.toInt
    )
  }

  def segmentOf(entry: SimulationState.MovementEntry, profile: Int, speed: Int, moved: Long): Option[Segment] =
    Option.when(MovementTable.Walking.contains(entry.status)) {
      val next = entry.path(entry.step + 1)
      val length = lengthOf(profile = profile, from = entry.location, to = next)
      Segment(
        from = locationAt(entry.location),
        to = locationAt(next),
        start = Tick(Math.max(0L, moved - entry.progress / speed)),
        end = Tick(moved + Math.max(1, Math.ceilDiv(length - entry.progress, speed)))
      )
    }

  @tailrec
  private def walk(
    entry: SimulationState.MovementEntry,
    profile: Int,
    tick: Tick,
    stop: Option[MovementStatus],
    field: Option[FlowField],
    random: () => RandomStream,
    remaining: Long,
    entered: Vector[Int],
    occupies: Boolean
  ): Motion.Advanced = {
    val length = lengthOf(profile = profile, from = entry.location, to = entry.path(entry.step + 1))
    if (remaining < length) Motion.Advanced(entry = entry.copy(progress = remaining.toInt), entered = entered)
    else {
      val next = entry.path(entry.step + 1)
      val arrived = enter(
        entry = entry.copy(location = next, step = entry.step + 1, progress = 0, held = false),
        profile = profile,
        tick = tick,
        stop = stop,
        field = field,
        random = random
      )
      if (MovementTable.Walking.contains(arrived.status) && !occupies)
        walk(
          entry = arrived,
          profile = profile,
          tick = tick,
          stop = stop,
          field = field,
          random = random,
          remaining = remaining - length,
          entered = entered :+ next,
          occupies = occupies
        )
      else Motion.Advanced(entry = arrived, entered = entered :+ next)
    }
  }

  private def enter(
    entry: SimulationState.MovementEntry,
    profile: Int,
    tick: Tick,
    stop: Option[MovementStatus],
    field: Option[FlowField],
    random: () => RandomStream
  ): SimulationState.MovementEntry = {
    val layer = layerAt(entry.location)
    val costs = costsOf(profile = profile, layer = layer, roam = entry.roam)
    if (tiles.weightAt(layer = layer, costs = costs, tile = tileAt(entry.location)) == 0)
      halted(entry = entry, status = MovementStatus.RoadLost)
    else
      entry.roam match {
        case Some(roam) => roamed(entry = entry, roam = roam, costs = costs, tick = tick, random = random)
        case None       =>
          val current = entry.versions.map((key, _) => key -> versionAt(key))
          stop match {
            case Some(MovementStatus.Waiting)                                      => replanned(entry = entry, tick = tick)
            case Some(status)                                                      => halted(entry = entry, status = status)
            case None if current != entry.versions && !isValidFrom(entry, profile) => replanned(entry = entry, tick = tick)
            case None if entry.step == entry.path.size - 1                         =>
              field.fold(halted(entry = entry, status = MovementStatus.Arrived)) { found =>
                followed(entry = entry, next = found.next(tileAt(entry.location)), tick = tick)
              }
            case None => entry.copy(versions = current)
          }
      }
  }

  private def roamed(
    entry: SimulationState.MovementEntry,
    roam: SimulationState.Roam,
    costs: MovementRegistry.Costs,
    tick: Tick,
    random: () => RandomStream
  ): SimulationState.MovementEntry =
    if (roam.remaining == 1) replanned(entry = entry, tick = tick)
    else {
      val layer = layerAt(entry.location)
      val here = tileAt(entry.location)
      val previous = tileAt(entry.path(entry.step - 1))
      val arms = NetworkGraph.Directions
        .flatMap(neighbour(here, _))
        .filter(tile => tiles.isStep(layer = layer, costs = costs, from = here, to = tile))
      val forward = arms.filter(_ != previous)
      val next =
        if (forward.size < 2) forward.headOption.orElse(arms.headOption)
        else {
          val choices = if (roam.choice == Roaming.JunctionChoice.Uniform) arms else forward
          Some(choices(random().nextInt(choices.size)))
        }
      next.fold(halted(entry = entry, status = MovementStatus.Failed)) { tile =>
        stepped(entry = entry.copy(roam = Some(roam.copy(remaining = roam.remaining - 1))), tile = tile)
      }
    }

  private def followed(entry: SimulationState.MovementEntry, next: FlowField.Next, tick: Tick): SimulationState.MovementEntry =
    next match {
      case FlowField.Next.Arrived      => halted(entry = entry, status = MovementStatus.Arrived)
      case FlowField.Next.Toward(tile) => stepped(entry = entry, tile = tile)
      case FlowField.Next.Unreachable  => replanned(entry = entry, tick = tick)
    }

  private def stepped(entry: SimulationState.MovementEntry, tile: TileCoordinate): SimulationState.MovementEntry = {
    val path = Vector(entry.location, stepOf(layer = layerAt(entry.location), tile = tile))
    entry.copy(path = path, versions = versionsOf(path), step = 0)
  }

  private def neighbour(tile: TileCoordinate, direction: Int): Option[TileCoordinate] =
    NetworkGraph.neighbourOf(size = size, tile = tile, direction = direction)

  private def versionAt(key: Int): Long =
    tiles.versionOf(layer = key / size.chunkCount, chunk = key % size.chunkCount)

  def isCurrent(entry: SimulationState.MovementEntry): Boolean =
    entry.versions.forall((key, version) => versionAt(key) == version)

  def isValidFrom(entry: SimulationState.MovementEntry, profile: Int): Boolean = {
    val ahead = entry.path.drop(entry.step)
    ahead.lazyZip(ahead.drop(1)).forall((from, to) => isValid(profile = profile, roam = entry.roam, from = from, to = to))
  }

  private def isValid(profile: Int, roam: Option[SimulationState.Roam], from: Int, to: Int): Boolean = {
    val layer = layerAt(from)
    if (layer == layerAt(to))
      tiles.isStep(
        layer = layer,
        costs = costsOf(profile = profile, layer = layer, roam = roam),
        from = tileAt(from),
        to = tileAt(to)
      )
    else tiles.crossingsFrom(profile = profile, layer = layer, tile = tileAt(from)).exists(_._1 == layerAt(to))
  }

  private def cornerOf(from: Int, to: Int): Int =
    stepOf(layer = layerAt(from), tile = TileCoordinate(x = tileAt(to).x, y = tileAt(from).y))

  private def halted(entry: SimulationState.MovementEntry, status: MovementStatus): SimulationState.MovementEntry =
    entry.copy(status = status, path = Vector.empty, versions = Vector.empty, step = 0, progress = 0, roam = None)

  private def replanned(entry: SimulationState.MovementEntry, tick: Tick): SimulationState.MovementEntry =
    entry.copy(
      status = MovementStatus.Waiting,
      requested = tick,
      target = EntityId.Empty,
      path = Vector.empty,
      versions = Vector.empty,
      step = 0,
      progress = 0,
      roam = None
    )
}

object Motion {
  val Stage: Int = 3

  val RoamJunction: RandomPurpose = RandomPurpose("roam-junction")
  val RoamWalk: RandomPurpose = RandomPurpose("roam-walk")

  private val Centre: Int = Movement.Straight / 2

  final case class Advanced(entry: SimulationState.MovementEntry, entered: Vector[Int])

  private def isIn(mask: Int, movementClass: Int): Boolean =
    (mask & (1 << movementClass)) != 0
}
