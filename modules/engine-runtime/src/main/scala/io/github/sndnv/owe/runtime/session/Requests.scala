package io.github.sndnv.owe.runtime.session

import io.github.sndnv.owe.api.core.SpaceId
import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.input.CoreAction
import io.github.sndnv.owe.api.input.InputAction
import io.github.sndnv.owe.protocol.input.CorePayload
import io.github.sndnv.owe.protocol.input.UndoAction
import io.github.sndnv.owe.protocol.replay.InputRecord
import io.github.sndnv.owe.protocol.session.Input
import io.github.sndnv.owe.protocol.session.Probe
import io.github.sndnv.owe.runtime.replay.ReplayRecords

import scala.collection.immutable.SortedSet
import scala.util.Try

private[session] object Requests {
  private val SequenceBits: Int = 32
  private val SequenceLimit: Long = 1L << SequenceBits

  def input(session: Long, input: Input, tick: Tick): Either[SessionRejection, InputAction] =
    for {
      sequence <- scoped(session = session, sequence = input.sequence)
      payload <- input.payload match {
        case Input.Payload.Core(core)     => scoped(session = session, core = core).map(InputRecord.Payload.Core(_))
        case Input.Payload.Module(module) => Right(InputRecord.Payload.Module(module))
        case Input.Payload.Empty          => Left(SessionRejection.InvalidRequest)
      }
      action <- valid(
        ReplayRecords.toAction(
          tick = tick,
          record = InputRecord(player = SessionHub.Player.value, sequence = sequence, space = input.space, payload = payload)
        )
      )
    } yield action

  def probe(session: Long, probe: Probe): Either[SessionRejection, (SpaceId, CoreAction)] =
    for {
      core <- probe.action.toRight(SessionRejection.InvalidRequest)
      owned <- scoped(session = session, core = core)
      converted <- valid(ReplayRecords.toCoreAction(owned).map(SpaceId(probe.space) -> _))
      action <- converted.toRight(SessionRejection.InvalidRequest)
    } yield action

  def entities(values: Seq[Long]): Either[SessionRejection, SortedSet[EntityId]] =
    valid(SortedSet.from(values.map(EntityId.fromValue)))
      .filterOrElse(!_.contains(EntityId.Empty), SessionRejection.InvalidRequest)

  def tick(value: Long): Either[SessionRejection, Tick] =
    valid(Tick(value))

  def sessionOf(sequence: Long): Long = sequence >>> SequenceBits

  def sequenceOf(sequence: Long): Long = sequence & (SequenceLimit - 1L)

  private def scoped(session: Long, sequence: Long): Either[SessionRejection, Long] =
    Either.cond(
      sequence >= 0L && sequence < SequenceLimit,
      (session << SequenceBits) | sequence,
      SessionRejection.InvalidRequest
    )

  private def scoped(session: Long, core: CorePayload): Either[SessionRejection, CorePayload] =
    core.action match {
      case CorePayload.Action.Undo(undo) =>
        scoped(session = session, sequence = undo.sequence).map(sequence =>
          CorePayload(CorePayload.Action.Undo(UndoAction(sequence)))
        )
      case _ =>
        Right(core)
    }

  private def valid[A](convert: => A): Either[SessionRejection, A] =
    Try(convert).toEither.left.map(_ => SessionRejection.InvalidRequest)
}
