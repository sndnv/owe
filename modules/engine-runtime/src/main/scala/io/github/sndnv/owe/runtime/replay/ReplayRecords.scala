package io.github.sndnv.owe.runtime.replay

import com.google.protobuf.ByteString
import io.github.sndnv.owe.api.core.SpaceId
import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.input.ActionKind
import io.github.sndnv.owe.api.input.CoreAction
import io.github.sndnv.owe.api.input.InputAction
import io.github.sndnv.owe.api.input.Payload
import io.github.sndnv.owe.api.input.PlayerId
import io.github.sndnv.owe.api.input.Routing
import io.github.sndnv.owe.api.map.Orientation
import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.api.map.TileRectangle
import io.github.sndnv.owe.protocol.input.CorePayload
import io.github.sndnv.owe.protocol.input.DemolishAction
import io.github.sndnv.owe.protocol.input.ModulePayload
import io.github.sndnv.owe.protocol.input.PlaceAction
import io.github.sndnv.owe.protocol.input.PlaceAreaAction
import io.github.sndnv.owe.protocol.input.PlaceLineAction
import io.github.sndnv.owe.protocol.input.SlotRecord
import io.github.sndnv.owe.protocol.input.UndoAction
import io.github.sndnv.owe.protocol.replay.ChecksumRecord
import io.github.sndnv.owe.protocol.replay.InputRecord
import io.github.sndnv.owe.runtime.verification.Checksums

import scala.collection.immutable.SortedMap

private[runtime] object ReplayRecords {
  def toRecord(action: InputAction): InputRecord =
    action.payload match {
      case Payload.Core(core) =>
        InputRecord(
          player = action.player.value,
          sequence = action.sequence,
          space = action.space.value,
          payload = InputRecord.Payload.Core(CorePayload(action = core match {
            case CoreAction.Place(entityType, origin, orientation, slot) =>
              CorePayload.Action.Place(
                PlaceAction(
                  `type` = entityType,
                  x = origin.x,
                  y = origin.y,
                  orientation = orientation.map(_.ordinal),
                  slot = slot.map(target => SlotRecord(target.parent.value, target.index))
                )
              )
            case CoreAction.PlaceLine(entityType, from, to, routing) =>
              CorePayload.Action.PlaceLine(
                PlaceLineAction(
                  `type` = entityType,
                  fromX = from.x,
                  fromY = from.y,
                  toX = to.x,
                  toY = to.y,
                  routing = routing.ordinal
                )
              )
            case CoreAction.PlaceArea(entityType, area) =>
              CorePayload.Action.PlaceArea(
                PlaceAreaAction(
                  `type` = entityType,
                  x = area.origin.x,
                  y = area.origin.y,
                  width = area.width,
                  height = area.height
                )
              )
            case CoreAction.Demolish(area) =>
              CorePayload.Action.Demolish(
                DemolishAction(x = area.origin.x, y = area.origin.y, width = area.width, height = area.height)
              )
            case CoreAction.Undo(sequence) =>
              CorePayload.Action.Undo(UndoAction(sequence))
          }))
        )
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
      case InputRecord.Payload.Core(core) =>
        val action = toCoreAction(core).getOrElse(
          throw IllegalArgumentException(
            s"Input [${record.player}/${record.sequence}] at tick [${tick.value}] has no core action"
          )
        )
        InputAction(
          tick = tick,
          player = PlayerId(record.player),
          sequence = record.sequence,
          space = SpaceId(record.space),
          payload = Payload.Core(action)
        )
      case InputRecord.Payload.Module(module) =>
        InputAction(
          tick = tick,
          player = PlayerId(record.player),
          sequence = record.sequence,
          space = SpaceId(record.space),
          payload = Payload.Module(
            kind = ActionKind(module.kind),
            target = module.target.map(EntityId.fromValue),
            body = IArray.from(module.body.toByteArray)
          )
        )
      case InputRecord.Payload.Empty =>
        throw IllegalArgumentException(s"Input [${record.player}/${record.sequence}] at tick [${tick.value}] has no payload")
    }

  def toCoreAction(core: CorePayload): Option[CoreAction] =
    core.action match {
      case CorePayload.Action.Place(place) =>
        Some(
          CoreAction.Place(
            entityType = place.`type`,
            origin = TileCoordinate(x = place.x, y = place.y),
            orientation = place.orientation.map(Orientation.fromValue),
            slot = place.slot.map(slot => CoreAction.Slot(EntityId.fromValue(slot.parent), slot.index))
          )
        )
      case CorePayload.Action.PlaceLine(line) =>
        Some(
          CoreAction.PlaceLine(
            entityType = line.`type`,
            from = TileCoordinate(x = line.fromX, y = line.fromY),
            to = TileCoordinate(x = line.toX, y = line.toY),
            routing = Routing.fromValue(line.routing)
          )
        )
      case CorePayload.Action.PlaceArea(area) =>
        Some(
          CoreAction.PlaceArea(
            entityType = area.`type`,
            area = TileRectangle(origin = TileCoordinate(x = area.x, y = area.y), width = area.width, height = area.height)
          )
        )
      case CorePayload.Action.Demolish(demolish) =>
        Some(
          CoreAction.Demolish(
            TileRectangle(
              origin = TileCoordinate(x = demolish.x, y = demolish.y),
              width = demolish.width,
              height = demolish.height
            )
          )
        )
      case CorePayload.Action.Undo(undo) =>
        Some(CoreAction.Undo(undo.sequence))
      case CorePayload.Action.Empty =>
        None
    }

  def toChecksums(subsystems: Seq[String], record: ChecksumRecord): Checksums = {
    require(
      record.values.size == subsystems.size,
      s"Checksums for tick [${record.tick}] have [${record.values.size}] values for [${subsystems.size}] subsystems"
    )
    Checksums(Tick(record.tick), SortedMap.from(subsystems.zip(record.values)))
  }
}
