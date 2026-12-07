package io.github.sndnv.owe.game.testbed.town

import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.entity.WakeRequest
import io.github.sndnv.owe.api.event.Event
import io.github.sndnv.owe.api.event.EventHandler
import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.api.map.TileRectangle
import io.github.sndnv.owe.api.system.SimulationSystem
import io.github.sndnv.owe.api.system.SystemStage
import io.github.sndnv.owe.api.system.SystemView

final class TownSystems(types: TownTypes, parameters: TownParameters) {
  import types.Home
  import types.Ledger
  import types.Market
  import types.Walker

  object Dispatch
      extends SimulationSystem[Vector[EntityId]](
        name = "testbed-town.dispatch",
        stage = SystemStage.AfterTerrain,
        cadence = parameters.dispatchCadence,
        offset = parameters.dispatchOffset
      ) {
    override def compute(context: SystemView.Compute): Vector[EntityId] = {
      val targets = Vector.newBuilder[EntityId]
      context.foreach(Market) { market =>
        val area = context.placementOf(market).area
        val x = Math.max(0, area.origin.x - parameters.appealRange)
        val y = Math.max(0, area.origin.y - parameters.appealRange)
        val around = TileRectangle(
          origin = TileCoordinate(x = x, y = y),
          width = area.origin.x + area.width + parameters.appealRange - x,
          height = area.origin.y + area.height + parameters.appealRange - y
        )
        val homes = Vector.newBuilder[EntityId]
        context.foreach(Home, around)(homes += _)
        targets ++= homes.result().headOption
      }
      targets.result()
    }

    override def commit(context: SystemView.Commit, result: Vector[EntityId]): Unit =
      result.foreach { home =>
        context.spawn(Walker, WakeRequest.at(Tick(context.tick.value + 1L))) { walker =>
          walker.set(Walker.target, home)
          walker.set(Walker.steps, parameters.walkerSteps)
        }: Unit
      }
  }

  object Survey
      extends SimulationSystem[Int](
        name = "testbed-town.survey",
        stage = SystemStage.AfterWalkers,
        cadence = parameters.surveyCadence,
        offset = 0L
      ) {
    override def compute(context: SystemView.Compute): Int = {
      var total = 0
      context.foreach(Home)(home => total += context.get(Home.residents, home))
      total
    }

    override def commit(context: SystemView.Commit, result: Int): Unit =
      context.foreach(Ledger)(ledger => context.set(column = Ledger.residents, entity = ledger, value = result))
  }

  object Recall extends EventHandler {
    override val name: String = "testbed-town.recall"

    override def handle(context: SystemView.Commit, event: Event): Unit =
      event match {
        case TownEvents.Returned(walker) =>
          context.despawn(walker)
          context.foreach(Ledger)(ledger =>
            context.set(column = Ledger.returned, entity = ledger, value = context.get(Ledger.returned, ledger) + 1)
          )
        case TownEvents.Celebrated(_) =>
          context.foreach(Ledger)(ledger =>
            context.set(column = Ledger.celebrations, entity = ledger, value = context.get(Ledger.celebrations, ledger) + 1)
          )
      }
  }
}
