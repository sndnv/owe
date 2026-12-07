package io.github.sndnv.owe.api.placement

import io.github.sndnv.owe.api.input.Outcome
import io.github.sndnv.owe.api.input.Rejection
import io.github.sndnv.owe.api.map.TileCoordinate

import scala.collection.immutable.SortedMap

enum ProbeResult {
  case Placing(plan: PlacementPlan, price: Long, reasons: SortedMap[TileCoordinate, String])
  case Demolishing(plan: DemolitionPlan, price: Long)
  case Undoing(plan: UndoPlan, price: Long)
  case Rejected(rejection: Rejection)

  def outcome: Outcome =
    this match {
      case Placing(plan, _, _)               => if (plan.skipped.isEmpty) Outcome.Accepted else Outcome.Partial(plan.skipped)
      case Demolishing(_, _) | Undoing(_, _) => Outcome.Accepted
      case Rejected(rejection)               => Outcome.Rejected(rejection)
    }
}
