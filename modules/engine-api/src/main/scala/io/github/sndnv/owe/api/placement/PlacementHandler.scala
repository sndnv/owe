package io.github.sndnv.owe.api.placement

import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.entity.SpawnContext
import io.github.sndnv.owe.api.input.Rejection
import io.github.sndnv.owe.api.system.SystemView

trait PlacementHandler {
  def validate(view: SystemView, plan: PlacementPlan): PlacementHandler.Verdict

  def initialize(context: SpawnContext, candidate: Candidate): Unit

  def apply(context: SystemView.Commit, plan: PlacementPlan, price: Long, placed: Vector[EntityId]): Unit

  def validate(view: SystemView, plan: DemolitionPlan): PlacementHandler.Verdict

  def apply(context: SystemView.Commit, plan: DemolitionPlan, price: Long): Unit

  def validate(view: SystemView, plan: UndoPlan): PlacementHandler.Verdict

  def apply(context: SystemView.Commit, plan: UndoPlan, price: Long, restored: Vector[EntityId]): Unit
}

object PlacementHandler {
  enum Verdict {
    case Approved(price: Long)
    case Rejected(rejection: Rejection)
  }

  object Free extends PlacementHandler {
    override def validate(view: SystemView, plan: PlacementPlan): Verdict = Verdict.Approved(price = 0L)

    override def initialize(context: SpawnContext, candidate: Candidate): Unit = ()

    override def apply(context: SystemView.Commit, plan: PlacementPlan, price: Long, placed: Vector[EntityId]): Unit = ()

    override def validate(view: SystemView, plan: DemolitionPlan): Verdict = Verdict.Approved(price = 0L)

    override def apply(context: SystemView.Commit, plan: DemolitionPlan, price: Long): Unit = ()

    override def validate(view: SystemView, plan: UndoPlan): Verdict = Verdict.Approved(price = 0L)

    override def apply(context: SystemView.Commit, plan: UndoPlan, price: Long, restored: Vector[EntityId]): Unit = ()
  }
}
