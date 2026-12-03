package io.github.sndnv.owe.runtime.replay

import com.google.protobuf.ByteString
import io.github.sndnv.owe.api.core.SpaceId
import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.input.ActionKind
import io.github.sndnv.owe.api.input.InputAction
import io.github.sndnv.owe.api.input.Payload
import io.github.sndnv.owe.api.input.PlayerId
import io.github.sndnv.owe.protocol.replay.ChecksumRecord
import io.github.sndnv.owe.protocol.replay.InputRecord
import io.github.sndnv.owe.protocol.replay.ModulePayload
import io.github.sndnv.owe.runtime.verification.Checksums

import scala.collection.immutable.SortedMap

private[runtime] object ReplayRecords {
  def toRecord(action: InputAction): InputRecord =
    action.payload match {
      case Payload.Module(kind, target, body) =>
        InputRecord(
          player = action.player.value,
          sequence = action.sequence,
          space = action.space.value,
          payload = InputRecord.Payload.Module(
            ModulePayload(
              kind = kind.name,
              target = target.map(_.value),
              body = ByteString.copyFrom(IArray.genericWrapArray(body).toArray)
            )
          )
        )
    }

  def toAction(tick: Tick, record: InputRecord): InputAction =
    record.payload match {
      case InputRecord.Payload.Module(module) =>
        InputAction(
          tick = tick,
          player = PlayerId(record.player),
          sequence = record.sequence,
          space = SpaceId(record.space),
          payload =
            Payload.Module(ActionKind(module.kind), module.target.map(EntityId.fromValue), IArray.from(module.body.toByteArray))
        )
      case InputRecord.Payload.Empty =>
        throw IllegalArgumentException(s"Input [${record.player}/${record.sequence}] at tick [${tick.value}] has no payload")
    }

  def toChecksums(subsystems: Seq[String], record: ChecksumRecord): Checksums = {
    require(
      record.values.size == subsystems.size,
      s"Checksums for tick [${record.tick}] have [${record.values.size}] values for [${subsystems.size}] subsystems"
    )
    Checksums(Tick(record.tick), SortedMap.from(subsystems.zip(record.values)))
  }
}
