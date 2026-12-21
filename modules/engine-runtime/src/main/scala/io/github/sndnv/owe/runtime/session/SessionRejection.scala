package io.github.sndnv.owe.runtime.session

import io.github.sndnv.owe.api.text.TextRef

enum SessionRejection {
  case HelloRequired, InvalidRequest, InputDiscarded, CapabilityMissing, UnknownSpace, InvalidViewport, InvalidRate
  case InvalidDetail, UnknownOverlay, LoopFailed

  def text: TextRef =
    this match {
      case HelloRequired     => TextRef(key = "owe.session.hello-required")
      case InvalidRequest    => TextRef(key = "owe.session.invalid-request")
      case InputDiscarded    => TextRef(key = "owe.session.input-discarded")
      case CapabilityMissing => TextRef(key = "owe.session.capability-missing")
      case UnknownSpace      => TextRef(key = "owe.session.unknown-space")
      case InvalidViewport   => TextRef(key = "owe.session.invalid-viewport")
      case InvalidRate       => TextRef(key = "owe.session.invalid-rate")
      case InvalidDetail     => TextRef(key = "owe.session.invalid-detail")
      case UnknownOverlay    => TextRef(key = "owe.session.unknown-overlay")
      case LoopFailed        => TextRef(key = "owe.session.loop-failed")
    }
}
