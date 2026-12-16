package io.github.sndnv.owe.api.movement

enum MovementStatus {
  case Idle, Waiting, Moving, Arrived, Failed, GoalLost, RoadLost, Roaming, Blocked
}
