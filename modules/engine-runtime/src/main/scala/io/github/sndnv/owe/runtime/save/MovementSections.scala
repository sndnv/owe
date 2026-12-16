package io.github.sndnv.owe.runtime.save

import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.api.movement.Goal
import io.github.sndnv.owe.api.movement.Hub
import io.github.sndnv.owe.api.movement.MovementStatus
import io.github.sndnv.owe.api.movement.Roaming
import io.github.sndnv.owe.protocol.save.CandidatesGoalSection
import io.github.sndnv.owe.protocol.save.GoalSection
import io.github.sndnv.owe.protocol.save.HubDirectionKind
import io.github.sndnv.owe.protocol.save.HubSection
import io.github.sndnv.owe.protocol.save.JunctionChoiceKind
import io.github.sndnv.owe.protocol.save.MovementEntrySection
import io.github.sndnv.owe.protocol.save.MovementLayerSection
import io.github.sndnv.owe.protocol.save.MovementSection
import io.github.sndnv.owe.protocol.save.MovementStatusKind
import io.github.sndnv.owe.protocol.save.RoamSection
import io.github.sndnv.owe.protocol.save.TileGoalSection
import io.github.sndnv.owe.simulation.SimulationState

private[runtime] object MovementSections {
  def toSection(movement: SimulationState.SpaceMovement): MovementSection =
    MovementSection(
      layers = movement.layers.map(layer => MovementLayerSection(layer = layer.layer, versions = layer.versions)),
      entries = movement.entries.map(toEntrySection),
      hubs = movement.hubs.map { hub =>
        HubSection(
          entity = hub.entity.value,
          layer = hub.layer,
          profile = hub.profile,
          direction = hub.direction match {
            case Hub.Direction.To   => HubDirectionKind.HUB_DIRECTION_KIND_TO
            case Hub.Direction.From => HubDirectionKind.HUB_DIRECTION_KIND_FROM
          }
        )
      }
    )

  def toState(movement: MovementSection): SimulationState.SpaceMovement =
    SimulationState.SpaceMovement(
      layers = movement.layers.toVector.map(layer =>
        SimulationState.LayerVersions(layer = layer.layer, versions = layer.versions.toVector)
      ),
      entries = movement.entries.toVector.map(toEntry),
      hubs = movement.hubs.toVector.map(toHub)
    )

  private def toHub(hub: HubSection): Hub =
    Hub(
      entity = EntityId.fromValue(hub.entity),
      layer = hub.layer,
      profile = hub.profile,
      direction = hub.direction match {
        case HubDirectionKind.HUB_DIRECTION_KIND_TO   => Hub.Direction.To
        case HubDirectionKind.HUB_DIRECTION_KIND_FROM => Hub.Direction.From
        case other => throw IllegalArgumentException(s"Hub of entity [${hub.entity}] has an unknown direction [$other]")
      }
    )

  private def toEntrySection(entry: SimulationState.MovementEntry): MovementEntrySection =
    MovementEntrySection(
      entity = entry.entity.value,
      location = entry.location,
      status = toStatusKind(entry.status),
      goal = entry.goal.map(toGoalSection),
      priority = entry.priority,
      requested = entry.requested.value,
      target = entry.target.value,
      path = entry.path,
      versionKeys = entry.versions.map(_._1),
      versions = entry.versions.map(_._2),
      step = entry.step,
      progress = entry.progress,
      shared = entry.shared,
      roam = entry.roam.map { roam =>
        RoamSection(
          remaining = roam.remaining,
          choice = roam.choice match {
            case Roaming.JunctionChoice.Uniform               => JunctionChoiceKind.JUNCTION_CHOICE_KIND_UNIFORM
            case Roaming.JunctionChoice.UniformWithoutReverse =>
              JunctionChoiceKind.JUNCTION_CHOICE_KIND_UNIFORM_WITHOUT_REVERSE
          },
          blocked = roam.blocked,
          extra = roam.extra
        )
      },
      walks = entry.walks,
      held = entry.held,
      denied = entry.denied
    )

  private def toEntry(entry: MovementEntrySection): SimulationState.MovementEntry = {
    require(
      entry.versionKeys.size == entry.versions.size,
      s"Movement entry of entity [${entry.entity}] has [${entry.versionKeys.size}] version keys but [${entry.versions.size}] versions"
    )
    SimulationState.MovementEntry(
      entity = EntityId.fromValue(entry.entity),
      location = entry.location,
      status = toStatus(entry),
      goal = entry.goal.map(toGoal),
      shared = entry.shared,
      priority = entry.priority,
      requested = Tick(entry.requested),
      target = EntityId.fromValue(entry.target),
      path = entry.path.toVector,
      versions = entry.versionKeys.toVector.zip(entry.versions),
      step = entry.step,
      progress = entry.progress,
      walks = entry.walks,
      roam = entry.roam.map(roam => toRoam(entity = entry.entity, roam = roam)),
      held = entry.held,
      denied = entry.denied
    )
  }

  private def toRoam(entity: Long, roam: RoamSection): SimulationState.Roam =
    SimulationState.Roam(
      remaining = roam.remaining,
      choice = roam.choice match {
        case JunctionChoiceKind.JUNCTION_CHOICE_KIND_UNIFORM                 => Roaming.JunctionChoice.Uniform
        case JunctionChoiceKind.JUNCTION_CHOICE_KIND_UNIFORM_WITHOUT_REVERSE => Roaming.JunctionChoice.UniformWithoutReverse
        case other                                                           =>
          throw IllegalArgumentException(s"Movement entry of entity [$entity] has an unknown junction choice [$other]")
      },
      blocked = roam.blocked,
      extra = roam.extra
    )

  private def toStatusKind(status: MovementStatus): MovementStatusKind =
    status match {
      case MovementStatus.Idle     => MovementStatusKind.MOVEMENT_STATUS_KIND_IDLE
      case MovementStatus.Waiting  => MovementStatusKind.MOVEMENT_STATUS_KIND_WAITING
      case MovementStatus.Moving   => MovementStatusKind.MOVEMENT_STATUS_KIND_MOVING
      case MovementStatus.Arrived  => MovementStatusKind.MOVEMENT_STATUS_KIND_ARRIVED
      case MovementStatus.Failed   => MovementStatusKind.MOVEMENT_STATUS_KIND_FAILED
      case MovementStatus.GoalLost => MovementStatusKind.MOVEMENT_STATUS_KIND_GOAL_LOST
      case MovementStatus.RoadLost => MovementStatusKind.MOVEMENT_STATUS_KIND_ROAD_LOST
      case MovementStatus.Roaming  => MovementStatusKind.MOVEMENT_STATUS_KIND_ROAMING
      case MovementStatus.Blocked  => MovementStatusKind.MOVEMENT_STATUS_KIND_BLOCKED
    }

  private def toStatus(entry: MovementEntrySection): MovementStatus =
    entry.status match {
      case MovementStatusKind.MOVEMENT_STATUS_KIND_IDLE      => MovementStatus.Idle
      case MovementStatusKind.MOVEMENT_STATUS_KIND_WAITING   => MovementStatus.Waiting
      case MovementStatusKind.MOVEMENT_STATUS_KIND_MOVING    => MovementStatus.Moving
      case MovementStatusKind.MOVEMENT_STATUS_KIND_ARRIVED   => MovementStatus.Arrived
      case MovementStatusKind.MOVEMENT_STATUS_KIND_FAILED    => MovementStatus.Failed
      case MovementStatusKind.MOVEMENT_STATUS_KIND_GOAL_LOST => MovementStatus.GoalLost
      case MovementStatusKind.MOVEMENT_STATUS_KIND_ROAD_LOST => MovementStatus.RoadLost
      case MovementStatusKind.MOVEMENT_STATUS_KIND_ROAMING   => MovementStatus.Roaming
      case MovementStatusKind.MOVEMENT_STATUS_KIND_BLOCKED   => MovementStatus.Blocked
      case other => throw IllegalArgumentException(s"Movement entry of entity [${entry.entity}] has an unknown status [$other]")
    }

  private def toGoalSection(goal: Goal): GoalSection =
    goal match {
      case Goal.ToTile(layer, tile) =>
        GoalSection(kind = GoalSection.Kind.Tile(TileGoalSection(layer = layer, tile = tile.value)))
      case Goal.ToEntity(entity)            => GoalSection(kind = GoalSection.Kind.Entity(entity.value))
      case Goal.BestOf(candidates, maxCost) =>
        GoalSection(kind =
          GoalSection.Kind.Candidates(CandidatesGoalSection(entities = candidates.map(_.value), maxCost = maxCost))
        )
    }

  private def toGoal(goal: GoalSection): Goal =
    goal.kind match {
      case GoalSection.Kind.Tile(tile)             => Goal.ToTile(layer = tile.layer, tile = TileCoordinate.fromValue(tile.tile))
      case GoalSection.Kind.Entity(entity)         => Goal.ToEntity(EntityId.fromValue(entity))
      case GoalSection.Kind.Candidates(candidates) =>
        Goal.BestOf(candidates = candidates.entities.toVector.map(EntityId.fromValue), maxCost = candidates.maxCost)
      case GoalSection.Kind.Empty => throw IllegalArgumentException("Movement goals must have a kind")
    }
}
