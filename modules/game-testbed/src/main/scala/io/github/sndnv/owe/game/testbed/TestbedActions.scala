package io.github.sndnv.owe.game.testbed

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

final class TestbedActions(types: TestbedTypes, parameters: TestbedParameters) {
  import types.City
  import types.Farm
  import types.Market

  object SetTax extends ActionHandler.Untargeted {
    override val kind: ActionKind = TestbedActions.SetTax

    override def validate(context: SystemView, action: InputAction): Option[Rejection] =
      TestbedActions.byte(action) match {
        case Some(percent) if percent > parameters.maxTaxPercent => Some(TestbedRejection.TaxTooHigh)
        case Some(_)                                             => None
        case None                                                => Some(TestbedRejection.Malformed)
      }

    override def apply(context: SystemView.Commit, action: InputAction): Unit =
      TestbedActions.byte(action).foreach { percent =>
        context.foreach(City)(city => context.set(City.taxPercent, city, percent))
      }
  }

  object Found extends ActionHandler.Untargeted {
    override val kind: ActionKind = TestbedActions.Found

    override def validate(context: SystemView, action: InputAction): Option[Rejection] =
      TestbedActions.byte(action) match {
        case Some(homes) if homes == 0                                  => Some(TestbedRejection.Malformed)
        case Some(_) if context.count(Market) >= parameters.maxClusters => Some(TestbedRejection.TooManyClusters)
        case Some(_)                                                    => None
        case None                                                       => Some(TestbedRejection.Malformed)
      }

    override def apply(context: SystemView.Commit, action: InputAction): Unit =
      TestbedActions.byte(action).foreach { homes =>
        context.foreach(City)(city => types.cluster(context, city, homes))
      }
  }

  object Boost extends ActionHandler.Targeted {
    override val kind: ActionKind = TestbedActions.Boost

    override def validate(context: SystemView, action: InputAction): Option[Rejection] =
      action.payload match {
        case Payload.Module(_, target, _) =>
          target.filter(entity => context.typeOf(entity) != Farm).map(_ => TestbedRejection.NotAFarm)
      }
  }

  val all: Seq[ActionHandler] = Seq(SetTax, Found, Boost)
}

object TestbedActions {
  val SetTax: ActionKind = ActionKind("testbed.set-tax")
  val Found: ActionKind = ActionKind("testbed.found")
  val Boost: ActionKind = ActionKind("testbed.boost")

  def setTax(tick: Tick, player: PlayerId, sequence: Long, space: SpaceId, percent: Int): InputAction =
    InputAction(tick, player, sequence, space, Payload.Module(SetTax, None, IArray(percent.toByte)))

  def found(tick: Tick, player: PlayerId, sequence: Long, space: SpaceId, homes: Int): InputAction =
    InputAction(tick, player, sequence, space, Payload.Module(Found, None, IArray(homes.toByte)))

  def boost(tick: Tick, player: PlayerId, sequence: Long, space: SpaceId, farm: EntityId): InputAction =
    InputAction(tick, player, sequence, space, Payload.Module(Boost, Some(farm), IArray.empty[Byte]))

  private def byte(action: InputAction): Option[Int] =
    action.payload match {
      case Payload.Module(_, _, body) => if (body.length == 1) Some(body(0) & 0xff) else None
    }
}
