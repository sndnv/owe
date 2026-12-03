package io.github.sndnv.owe.game.testbed

import io.github.sndnv.owe.api.core.Fixed
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.event.Event
import io.github.sndnv.owe.api.event.EventHandler
import io.github.sndnv.owe.api.system.SimulationSystem
import io.github.sndnv.owe.api.system.SystemStage
import io.github.sndnv.owe.api.system.SystemView

final class TestbedSystems(types: TestbedTypes, parameters: TestbedParameters) {
  import types.City
  import types.Home
  import types.Market

  object Calendar extends SimulationSystem[Unit]("testbed.calendar", SystemStage.Start, parameters.dayLength, 0L) {
    override def compute(context: SystemView.Compute): Unit = ()

    override def commit(context: SystemView.Commit, result: Unit): Unit =
      context.foreach(City)(city => context.set(City.day, city, (context.tick.value / parameters.dayLength).toInt))
  }

  object Pricing
      extends SimulationSystem[Vector[(EntityId, Fixed)]](
        "testbed.pricing",
        SystemStage.AfterBuildings,
        parameters.pricingCadence,
        0L
      ) {
    override def compute(context: SystemView.Compute): Vector[(EntityId, Fixed)] = {
      val prices = Vector.newBuilder[(EntityId, Fixed)]
      context.foreach(Market) { market =>
        val stock = Math.min(context.get(Market.stock, market), parameters.priceCap)
        prices.addOne(market -> Fixed.ratio(parameters.priceBase, stock.toInt + 1)): Unit
      }
      prices.result()
    }

    override def commit(context: SystemView.Commit, result: Vector[(EntityId, Fixed)]): Unit =
      result.foreach((market, price) => context.set(Market.price, market, price))
  }

  object Census
      extends SimulationSystem[(Int, Int)]("testbed.census", SystemStage.End, parameters.censusCadence, parameters.censusOffset) {
    override def compute(context: SystemView.Compute): (Int, Int) = {
      var residents = 0
      context.foreach(Home)(home => residents += context.get(Home.population, home))
      (residents, context.random(TestbedPurposes.CensusAudit).nextInt(context.count(Home)))
    }

    override def commit(context: SystemView.Commit, result: (Int, Int)): Unit = {
      val (residents, audited) = result
      var position = 0
      context.foreach(Home) { home =>
        if (position == audited) context.wake(home)
        position += 1
      }
      context.foreach(City) { city =>
        val tax = residents.toLong * context.get(City.taxPercent, city).toLong / 100L
        context.set(City.censusPopulation, city, residents)
        context.set(City.census, city, context.tick)
        context.set(City.treasury, city, context.get(City.treasury, city) + tax)
        context.wake(city)
        context.emit(TestbedEvents.CensusTaken(city, residents))
        context.log.info(s"census residents=$residents tax=$tax")
      }
    }
  }

  object Statistics extends EventHandler {
    override val name: String = "testbed.statistics"

    override def handle(context: SystemView.Commit, event: Event): Unit =
      event match {
        case TestbedEvents.PopulationChanged(city, delta) =>
          context.set(City.population, city, context.get(City.population, city) + delta)
        case TestbedEvents.CensusTaken(city, residents) =>
          val reached = residents / parameters.milestoneStep
          if (reached > context.get(City.milestones, city)) {
            context.set(City.milestones, city, reached)
            context.emit(TestbedEvents.MilestoneReached(city, reached))
          }
        case TestbedEvents.MilestoneReached(_, _) => ()
      }
  }
}
