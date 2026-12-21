package io.github.sndnv.owe.runtime.session

import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.input.Outcome
import io.github.sndnv.owe.api.input.Rejection
import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.api.placement.Candidate
import io.github.sndnv.owe.api.placement.ProbeResult
import io.github.sndnv.owe.api.text.TextRef
import io.github.sndnv.owe.protocol.session.Accepted
import io.github.sndnv.owe.protocol.session.CandidateRecord
import io.github.sndnv.owe.protocol.session.ChecksumsReport
import io.github.sndnv.owe.protocol.session.DemolishingResult
import io.github.sndnv.owe.protocol.session.InputOutcome
import io.github.sndnv.owe.protocol.session.Partial
import io.github.sndnv.owe.protocol.session.PlacingResult
import io.github.sndnv.owe.protocol.session.ProbeOutcome
import io.github.sndnv.owe.protocol.session.Rejected
import io.github.sndnv.owe.protocol.session.SkippedTile
import io.github.sndnv.owe.protocol.session.SubsystemChecksum
import io.github.sndnv.owe.protocol.session.Text
import io.github.sndnv.owe.protocol.session.Tile
import io.github.sndnv.owe.protocol.session.TraceEvent as TraceRecord
import io.github.sndnv.owe.protocol.session.TraceEvents
import io.github.sndnv.owe.protocol.session.TraceKind
import io.github.sndnv.owe.protocol.session.UndoingResult
import io.github.sndnv.owe.protocol.session.WakeReasonKind
import io.github.sndnv.owe.runtime.verification.Checksums
import io.github.sndnv.owe.simulation.tick.TraceEvent

private[session] object Outcomes {
  def input(sequence: Long, outcome: Outcome, text: TextRef => Text): InputOutcome =
    InputOutcome(
      sequence = sequence,
      outcome = outcome match {
        case Outcome.Accepted            => InputOutcome.Outcome.Accepted(Accepted())
        case Outcome.Partial(skipped)    => InputOutcome.Outcome.Partial(Partial(skipped = skipped.map(tile)))
        case Outcome.Rejected(rejection) => InputOutcome.Outcome.Rejected(rejected(text(rejection.text)))
      }
    )

  def probe(sequence: Long, result: ProbeResult, text: TextRef => Text): ProbeOutcome =
    ProbeOutcome(
      sequence = sequence,
      outcome = result match {
        case ProbeResult.Placing(plan, price, reasons) =>
          ProbeOutcome.Outcome.Placing(
            PlacingResult(
              placements = plan.placements.map(candidate),
              skipped = reasons.toVector.map { (skipped, label) =>
                SkippedTile(tile = Some(tile(skipped)), reason = Some(text(Rejection.Engine.PlacementBlocked(label).text)))
              },
              price = price
            )
          )
        case ProbeResult.Demolishing(plan, price) =>
          ProbeOutcome.Outcome.Demolishing(DemolishingResult(entities = plan.entities.map(_.value), price = price))
        case ProbeResult.Undoing(plan, price) =>
          ProbeOutcome.Outcome.Undoing(
            UndoingResult(
              removing = plan.removing.map(_.value),
              restoring = plan.restoring.map(candidate),
              price = price
            )
          )
        case ProbeResult.Rejected(rejection) =>
          ProbeOutcome.Outcome.Rejected(rejected(text(rejection.text)))
      }
    )

  def rejected(reason: Text): Rejected = Rejected(reason = Some(reason))

  def trace(tick: Tick, events: Vector[TraceEvent]): TraceEvents =
    TraceEvents(
      tick = tick.value,
      events = events.map { event =>
        TraceRecord(
          entity = event.entity.value,
          kind = kindOf(event.kind),
          other = event.other.value,
          reason = event.reason.fold(WakeReasonKind.WAKE_REASON_KIND_UNSPECIFIED)(reasonOf),
          detail = event.detail
        )
      }
    )

  def checksums(checksums: Checksums): ChecksumsReport =
    ChecksumsReport(
      tick = checksums.tick.value,
      values = checksums.subsystems.toVector.map((subsystem, value) => SubsystemChecksum(subsystem = subsystem, value = value))
    )

  private def candidate(candidate: Candidate): CandidateRecord =
    CandidateRecord(
      `type` = candidate.entityType.name,
      x = candidate.origin.x,
      y = candidate.origin.y,
      orientation = candidate.orientation.ordinal,
      variant = candidate.variant,
      footprint = candidate.entityType.placement.toVector.flatMap { placement =>
        placement
          .oriented(variant = candidate.variant, orientation = candidate.orientation)
          .footprint
          .offsets
          .map(offset => Tile(x = candidate.origin.x + offset.dx, y = candidate.origin.y + offset.dy))
      }
    )

  private def tile(coordinate: TileCoordinate): Tile = Tile(x = coordinate.x, y = coordinate.y)

  private def kindOf(kind: TraceEvent.Kind): TraceKind =
    kind match {
      case TraceEvent.Kind.MessageIn  => TraceKind.TRACE_KIND_MESSAGE_IN
      case TraceEvent.Kind.MessageOut => TraceKind.TRACE_KIND_MESSAGE_OUT
      case TraceEvent.Kind.Wake       => TraceKind.TRACE_KIND_WAKE
      case TraceEvent.Kind.PathQueued => TraceKind.TRACE_KIND_PATH_QUEUED
      case TraceEvent.Kind.PathServed => TraceKind.TRACE_KIND_PATH_SERVED
      case TraceEvent.Kind.Spawned    => TraceKind.TRACE_KIND_SPAWNED
      case TraceEvent.Kind.Despawned  => TraceKind.TRACE_KIND_DESPAWNED
    }

  private def reasonOf(reason: TraceEvent.Reason): WakeReasonKind =
    reason match {
      case TraceEvent.Reason.Timer          => WakeReasonKind.WAKE_REASON_KIND_TIMER
      case TraceEvent.Reason.Message        => WakeReasonKind.WAKE_REASON_KIND_MESSAGE
      case TraceEvent.Reason.Command        => WakeReasonKind.WAKE_REASON_KIND_COMMAND
      case TraceEvent.Reason.PathReady      => WakeReasonKind.WAKE_REASON_KIND_PATH_READY
      case TraceEvent.Reason.Arrived        => WakeReasonKind.WAKE_REASON_KIND_ARRIVED
      case TraceEvent.Reason.Failed         => WakeReasonKind.WAKE_REASON_KIND_FAILED
      case TraceEvent.Reason.Blocked        => WakeReasonKind.WAKE_REASON_KIND_BLOCKED
      case TraceEvent.Reason.GoalLost       => WakeReasonKind.WAKE_REASON_KIND_GOAL_LOST
      case TraceEvent.Reason.RoadLost       => WakeReasonKind.WAKE_REASON_KIND_ROAD_LOST
      case TraceEvent.Reason.NetworkChanged => WakeReasonKind.WAKE_REASON_KIND_NETWORK_CHANGED
      case TraceEvent.Reason.Step           => WakeReasonKind.WAKE_REASON_KIND_STEP
      case TraceEvent.Reason.System         => WakeReasonKind.WAKE_REASON_KIND_SYSTEM
    }
}
