package io.github.sndnv.owe.api.input

import io.github.sndnv.owe.api.system.SystemView

sealed trait ActionHandler {
  def kind: ActionKind

  def validate(context: SystemView, action: InputAction): Option[Rejection]
}

object ActionHandler {
  trait Untargeted extends ActionHandler {
    def apply(context: SystemView.Commit, action: InputAction): Unit
  }

  trait Targeted extends ActionHandler
}
