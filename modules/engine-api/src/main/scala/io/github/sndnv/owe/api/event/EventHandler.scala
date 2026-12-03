package io.github.sndnv.owe.api.event

import io.github.sndnv.owe.api.system.SystemView

trait EventHandler {
  def name: String

  def handle(context: SystemView.Commit, event: Event): Unit
}
