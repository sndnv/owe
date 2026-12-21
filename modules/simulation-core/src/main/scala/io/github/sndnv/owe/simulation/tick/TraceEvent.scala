package io.github.sndnv.owe.simulation.tick

import io.github.sndnv.owe.api.entity.EntityId

final case class TraceEvent(
  entity: EntityId,
  kind: TraceEvent.Kind,
  other: EntityId = EntityId.Empty,
  reason: Option[TraceEvent.Reason] = None,
  detail: String = ""
)

object TraceEvent {
  enum Kind {
    case MessageIn, MessageOut, Wake, PathQueued, PathServed, Spawned, Despawned
  }

  enum Reason {
    case Timer, Message, Command, PathReady, Arrived, Failed, Blocked, GoalLost, RoadLost, NetworkChanged, Step, System
  }
}
