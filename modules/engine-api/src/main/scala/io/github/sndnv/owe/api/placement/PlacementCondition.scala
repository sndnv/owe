package io.github.sndnv.owe.api.placement

import io.github.sndnv.owe.api.system.SystemView

trait PlacementCondition {
  def name: String

  def cost: Condition.Cost

  def check(view: SystemView, candidate: Candidate, planned: Vector[Candidate]): Boolean
}
