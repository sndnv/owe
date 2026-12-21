package io.github.sndnv.owe.runtime.loop

import io.github.sndnv.owe.api.text.TextRef

enum LoopRejection {
  case CheckpointsDisabled, InputsOutstanding, TickNotReached, NoCheckpoint, InvalidStep, InvalidSpeed

  def text: TextRef =
    this match {
      case CheckpointsDisabled => TextRef(key = "owe.loop.checkpoints-disabled")
      case InputsOutstanding   => TextRef(key = "owe.loop.inputs-outstanding")
      case TickNotReached      => TextRef(key = "owe.loop.tick-not-reached")
      case NoCheckpoint        => TextRef(key = "owe.loop.no-checkpoint")
      case InvalidStep         => TextRef(key = "owe.loop.invalid-step")
      case InvalidSpeed        => TextRef(key = "owe.loop.invalid-speed")
    }
}
