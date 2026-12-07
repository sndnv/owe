package io.github.sndnv.owe.game.testbed.town

import io.github.sndnv.owe.api.core.SpaceId
import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.input.ActionHandler
import io.github.sndnv.owe.api.input.ActionKind
import io.github.sndnv.owe.api.input.InputAction
import io.github.sndnv.owe.api.input.Payload
import io.github.sndnv.owe.api.input.PlayerId
import io.github.sndnv.owe.api.input.Rejection
import io.github.sndnv.owe.api.system.SystemView

final class TownActions(types: TownTypes) {
  object Celebrate extends ActionHandler.Targeted {
    override val kind: ActionKind = TownActions.Celebrate

    override def validate(context: SystemView, action: InputAction): Option[Rejection] =
      action.payload match {
        case Payload.Module(_, target, _) => target.filter(context.typeOf(_) != types.Home).map(_ => TownRejection.NotAHome)
        case Payload.Core(_)              => Some(TownRejection.Malformed)
      }
  }

  val all: Seq[ActionHandler] = Seq(Celebrate)
}

object TownActions {
  val Celebrate: ActionKind = ActionKind("testbed-town.celebrate")

  def celebrate(tick: Tick, player: PlayerId, sequence: Long, space: SpaceId, home: EntityId): InputAction =
    InputAction(
      tick = tick,
      player = player,
      sequence = sequence,
      space = space,
      payload = Payload.Module(kind = Celebrate, target = Some(home), body = IArray.empty[Byte])
    )
}
