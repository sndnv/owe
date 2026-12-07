package io.github.sndnv.owe.game.testbed

import io.github.sndnv.owe.api.core.Fixed
import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.decay.DecayingCounter
import io.github.sndnv.owe.api.entity.EntityContext
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.entity.EntityType
import io.github.sndnv.owe.api.entity.Message
import io.github.sndnv.owe.api.entity.Phase
import io.github.sndnv.owe.api.entity.WakeRequest
import io.github.sndnv.owe.api.entity.column.Column
import io.github.sndnv.owe.api.entity.column.ColumnWriter
import io.github.sndnv.owe.api.input.Command
import io.github.sndnv.owe.api.system.SystemView

final class TestbedTypes(parameters: TestbedParameters) {
  private val One: Fixed = Fixed.fromInt(1)
  private val Variation: Fixed = Fixed.ratio(1, 20)

  object City extends EntityType(name = "testbed.city", phase = Phase.Terrain) {
    val day: Column.OfInt = intColumn("day", ColumnWriter.Systems)
    val population: Column.OfInt = intColumn("population", ColumnWriter.Systems)
    val censusPopulation: Column.OfInt = intColumn("census-population", ColumnWriter.Systems)
    val census: Column.OfTick = tickColumn("census", ColumnWriter.Systems)
    val treasury: Column.OfLong = longColumn("treasury", ColumnWriter.Systems)
    val taxPercent: Column.OfInt = intColumn("tax-percent", ColumnWriter.Systems)
    val milestones: Column.OfInt = intColumn("milestones", ColumnWriter.Systems)
    val acknowledged: Column.OfTick = tickColumn("acknowledged")

    override def update(context: EntityContext.Update): WakeRequest = {
      context.set(acknowledged, context.get(census))
      WakeRequest.Never
    }
  }

  object Field extends EntityType(name = "testbed.field", phase = Phase.Terrain) {
    val farm: Column.OfEntityId = entityColumn("farm")
    val growth: Column.OfFixed = fixedColumn("growth")
    val rate: Column.OfFixed = fixedColumn("rate")

    override def update(context: EntityContext.Update): WakeRequest = {
      val variation = context.random(TestbedPurposes.FieldYield).nextFixed() * Variation
      val grown = context.get(growth) + context.get(rate) + variation
      if (grown >= One) {
        context.send(context.get(farm), TestbedMessages.Harvest(parameters.harvestAmount))
        context.set(growth, grown - One)
      } else context.set(growth, grown)
      WakeRequest.at(Tick(context.tick.value + parameters.fieldInterval))
    }
  }

  object Farm extends EntityType(name = "testbed.farm", phase = Phase.Buildings) {
    val market: Column.OfEntityId = entityColumn("market")
    val stock: Column.OfInt = intColumn("stock")
    val boosted: Column.OfBoolean = booleanColumn("boosted")

    override def update(context: EntityContext.Update): WakeRequest = {
      val available = context.get(stock)
      if (available >= parameters.carrierLoad) {
        context.set(stock, available - parameters.carrierLoad)
        val destination = context.get(market)
        context.spawn(Carrier, WakeRequest.at(Tick(context.tick.value + parameters.carrierStep))) { carrier =>
          carrier.set(Carrier.destination, destination)
          carrier.set(Carrier.remaining, parameters.carrierTravel)
          carrier.set(Carrier.load, parameters.carrierLoad)
        }
      }
      WakeRequest.OnMessage
    }

    override def receive(context: EntityContext.Receive, source: EntityId, message: Message): Unit =
      message match {
        case TestbedMessages.Harvest(amount) =>
          val multiplier = if (context.get(boosted)) 2 else 1
          context.set(boosted, false)
          context.set(stock, context.get(stock) + amount * multiplier)
          context.log.debug(s"harvest amount=${amount * multiplier}")
        case Command(_) =>
          context.set(boosted, true)
      }
  }

  object Market extends EntityType(name = "testbed.market", phase = Phase.Buildings) {
    val city: Column.OfEntityId = entityColumn("city")
    val firstHome: Column.OfEntityId = entityColumn("first-home", ColumnWriter.Systems)
    val stock: Column.OfLong = longColumn("stock")
    val price: Column.OfFixed = fixedColumn("price", ColumnWriter.Systems)

    override def update(context: EntityContext.Update): WakeRequest = {
      val available = context.get(stock)
      if (available >= parameters.peddlerCost) {
        context.set(stock, available - parameters.peddlerCost)
        val start = context.get(firstHome)
        val budget =
          parameters.minPeddlerBudget + context.random(TestbedPurposes.PeddlerRoute).nextInt(parameters.peddlerBudgetRange)
        context.spawn(Peddler, WakeRequest.at(Tick(context.tick.value + parameters.peddlerStep))) { peddler =>
          peddler.set(Peddler.current, start)
          peddler.set(Peddler.budget, budget)
        }
      }
      WakeRequest.at(Tick(context.tick.value + parameters.marketInterval))
    }

    override def receive(context: EntityContext.Receive, source: EntityId, message: Message): Unit =
      message match {
        case TestbedMessages.Deliver(load) => context.set(stock, context.get(stock) + load.toLong)
      }
  }

  object Home extends EntityType(name = "testbed.home", phase = Phase.Buildings) {
    val city: Column.OfEntityId = entityColumn("city")
    val next: Column.OfEntityId = entityColumn("next", ColumnWriter.Systems)
    val population: Column.OfInt = intColumn("population")
    val access: Column.OfInt = intColumn("access")
    val accessSince: Column.OfTick = tickColumn("access-since")

    override def update(context: EntityContext.Update): WakeRequest = {
      val current = DecayingCounter.value(
        level = context.get(access),
        since = context.get(accessSince),
        now = context.tick,
        decay = parameters.accessDecay
      )
      val residents = context.get(population)
      if (current > 0 && residents < parameters.homeCapacity) change(context = context, residents = residents, delta = 1)
      else if (current == 0 && residents > 0) change(context = context, residents = residents, delta = -1)
      WakeRequest.at(Tick(context.tick.value + parameters.homeInterval))
    }

    override def receive(context: EntityContext.Receive, source: EntityId, message: Message): Unit =
      message match {
        case TestbedMessages.Visit =>
          context.set(access, parameters.maxAccess)
          context.set(accessSince, context.tick)
      }

    private def change(context: EntityContext.Update, residents: Int, delta: Int): Unit = {
      context.set(population, residents + delta)
      context.emit(TestbedEvents.PopulationChanged(context.get(city), delta))
    }
  }

  object Carrier extends EntityType(name = "testbed.carrier", phase = Phase.Walkers) {
    val destination: Column.OfEntityId = entityColumn("destination")
    val remaining: Column.OfInt = intColumn("remaining")
    val load: Column.OfInt = intColumn("load")

    override def update(context: EntityContext.Update): WakeRequest = {
      val left = context.get(remaining) - 1
      if (left > 0) {
        context.set(remaining, left)
        WakeRequest.at(Tick(context.tick.value + parameters.carrierStep))
      } else {
        context.send(context.get(destination), TestbedMessages.Deliver(context.get(load)))
        context.despawn()
        WakeRequest.Never
      }
    }
  }

  object Peddler extends EntityType(name = "testbed.peddler", phase = Phase.Walkers) {
    val current: Column.OfEntityId = entityColumn("current")
    val budget: Column.OfInt = intColumn("budget")

    override def update(context: EntityContext.Update): WakeRequest = {
      val home = context.get(current)
      context.send(home, TestbedMessages.Visit)
      context.set(current, context.get(Home.next, home))
      val left = context.get(budget) - 1
      if (left > 0) {
        context.set(budget, left)
        WakeRequest.at(Tick(context.tick.value + parameters.peddlerStep))
      } else {
        context.despawn()
        WakeRequest.Never
      }
    }
  }

  val all: Seq[EntityType] = Seq(City, Field, Farm, Market, Home, Carrier, Peddler)

  def cluster(context: SystemView.Setup, city: EntityId, homes: Int): Unit = {
    val next = context.tick.value + 1L
    val market = context.spawn(Market, WakeRequest.at(Tick(next)))(_.set(Market.city, city))
    val spawned = (0 until homes).map { position =>
      context.spawn(Home, WakeRequest.at(Tick(next + position.toLong % parameters.homeInterval)))(_.set(Home.city, city))
    }
    spawned.indices.foreach(position =>
      context.set(column = Home.next, entity = spawned(position), value = spawned((position + 1) % spawned.size))
    )
    context.set(column = Market.firstHome, entity = market, value = spawned.head)
    (0 until parameters.farmsPerCluster).foreach { position =>
      val farm = context.spawn(Farm, WakeRequest.OnMessage)(_.set(Farm.market, market))
      context.spawn(Field, WakeRequest.at(Tick(next + position.toLong))) { field =>
        field.set(Field.farm, farm)
        field.set(Field.rate, parameters.fieldRate)
      }: Unit
    }
  }
}
