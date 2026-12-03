package io.github.sndnv.owe.api.input

trait Rejection

object Rejection {
  enum Engine extends Rejection {
    case UnknownSpace, UnknownAction, TargetRequired, TargetNotAllowed, TargetNotAlive, TargetInOtherSpace, DuplicateInput
  }
}
