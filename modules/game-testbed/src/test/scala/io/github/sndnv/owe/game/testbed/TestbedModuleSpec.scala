package io.github.sndnv.owe.game.testbed

import io.github.sndnv.owe.api.core.Fixed
import io.github.sndnv.owe.api.core.SpaceId
import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.decay.Decay
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.entity.EntityType
import io.github.sndnv.owe.api.entity.column.Column
import io.github.sndnv.owe.api.input.ActionKind
import io.github.sndnv.owe.api.input.CoreAction
import io.github.sndnv.owe.api.input.InputAction
import io.github.sndnv.owe.api.input.Outcome
import io.github.sndnv.owe.api.input.Payload
import io.github.sndnv.owe.api.input.PlayerId
import io.github.sndnv.owe.api.log.LogLevel
import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.api.map.TileRectangle
import io.github.sndnv.owe.api.system.SystemView
import io.github.sndnv.owe.simulation.Simulation
import io.github.sndnv.owe.simulation.SimulationSettings
import io.github.sndnv.owe.simulation.log.LogSink
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.mutable

class TestbedModuleSpec extends AnyFlatSpec with Matchers {
  "A TestbedModule" should "lay out a city and its clusters in every space" in {
    val module = TestbedModule(clusters = 2)
    val simulation = create(module)
    import module.types.Carrier
    import module.types.City
    import module.types.Farm
    import module.types.Field
    import module.types.Home
    import module.types.Market
    import module.types.Peddler

    simulation.inspect(space) { view =>
      List(City, Market, Home, Farm, Field, Carrier, Peddler).map(view.count)
    } shouldBe List(1, 2, 30, 8, 8, 0, 0)

    val ring = simulation.inspect(space) { view =>
      val market = entities(view, Market).head
      val start = view.get(Market.firstHome, market)
      Iterator.iterate(start)(home => view.get(Home.next, home)).take(16).toList
    }
    ring.take(15).distinct.size shouldBe 15
    ring.last shouldBe ring.head
  }

  it should "grow fields into harvests that farms send to markets with carriers" in {
    val module = TestbedModule(clusters = 1)
    val simulation = create(module)
    import module.types.Carrier
    import module.types.Farm
    import module.types.Market

    val observed = observe(simulation, ticks = 120) { view =>
      (
        entities(view, Farm).map(view.get(Farm.stock, _)).sum,
        view.count(Carrier),
        entities(view, Market).map(view.get(Market.stock, _)).sum
      )
    }

    observed.map(_._1).max should be > 0
    observed.map(_._2).max should be > 0
    observed.map(_._3).max should be > 0L
    observed.map(_._2).sliding(2).exists(carriers => carriers(1) < carriers(0)) shouldBe true
  }

  it should "send peddlers along homes, which gain access and residents" in {
    val module = TestbedModule(clusters = 1)
    val simulation = create(module)
    import module.types.City
    import module.types.Home
    import module.types.Peddler

    val observed = observe(simulation, ticks = 250) { view =>
      val homes = entities(view, Home)
      val city = entities(view, City).head
      (view.count(Peddler), homes.map(view.get(Home.population, _)).sum, view.get(City.population, city))
    }

    observed.map(_._1).max should be > 0
    observed.last._2 should be > 0
    observed.foreach((_, residents, tracked) => tracked shouldBe residents)
  }

  it should "let homes lose residents when their access decays" in {
    val parameters = TestbedParameters(homeInterval = 5L, maxAccess = 1, accessDecay = Decay.Periodic(cadence = 10L, offset = 0L))
    val module = TestbedModule(clusters = 1, parameters)
    val simulation = create(module)
    import module.types.Home

    val observed = observe(simulation, ticks = 300)(view => entities(view, Home).map(view.get(Home.population, _)))

    val changes =
      observed.zip(observed.tail).flatMap((before, after) => before.zip(after).map((earlier, later) => later - earlier))
    changes should contain(1)
    changes should contain(-1)
  }

  it should "keep residents within the capacity of homes" in {
    val module = TestbedModule(clusters = 1, TestbedParameters(homeCapacity = 1))
    val simulation = create(module)
    import module.types.Home

    val observed = observe(simulation, ticks = 300)(view => entities(view, Home).map(view.get(Home.population, _)).max)

    observed.max shouldBe 1
  }

  it should "double the next harvest of boosted farms" in {
    val module = TestbedModule(clusters = 1)
    val simulation = create(module)
    import module.types.Farm

    val farm = simulation.inspect(space)(entities(_, Farm).head)
    simulation
      .submit(Seq(TestbedActions.boost(tick = Tick(0L), player = player, sequence = 1L, space = space, farm = farm)))
      .map(_.outcome) shouldBe List(Outcome.Accepted)

    val observed = observe(simulation, ticks = 60)(view => (view.get(Farm.boosted, farm), view.get(Farm.stock, farm)))

    observed.head shouldBe (true, 0)
    observed.find(!_._1).map(_._2) shouldBe Some(2 * TestbedParameters().harvestAmount)
  }

  it should "reject boosts for anything but farms" in {
    val module = TestbedModule(clusters = 1)
    val simulation = create(module)
    import module.types.Home

    val home = simulation.inspect(space)(entities(_, Home).head)

    simulation
      .submit(Seq(TestbedActions.boost(tick = Tick(0L), player = player, sequence = 1L, space = space, farm = home)))
      .map(_.outcome) shouldBe List(
      Outcome.Rejected(TestbedRejection.NotAFarm)
    )
  }

  it should "collect taxes at each census, waking the city" in {
    val module = TestbedModule(clusters = 1)
    val simulation = create(module)
    import module.types.City
    import module.types.Home

    simulation
      .submit(Seq(TestbedActions.setTax(tick = Tick(0L), player = player, sequence = 1L, space = space, percent = 10)))
      .map(_.outcome) shouldBe List(
      Outcome.Accepted
    )
    val censuses = observe(simulation, ticks = 110) { view =>
      val city = entities(view, City).head
      (view.tick.value - 1L, view.get(City.censusPopulation, city), entities(view, Home).map(view.get(Home.population, _)).sum)
    }.filter((tick, _, _) => tick % 50L == 7L)

    censuses.map(_._1) shouldBe List(7L, 57L, 107L)
    censuses.foreach((_, counted, residents) => counted shouldBe residents)

    simulation.inspect(space) { view =>
      val city = entities(view, City).head
      (
        view.get(City.taxPercent, city),
        view.get(City.treasury, city),
        view.get(City.census, city),
        view.get(City.acknowledged, city),
        view.get(City.day, city)
      )
    } shouldBe (10, censuses.map(_._2.toLong * 10L / 100L).sum, Tick(107L), Tick(107L), 2)
  }

  it should "reject invalid tax rates" in {
    val simulation = create(TestbedModule(clusters = 1))

    simulation
      .submit(
        Seq(
          TestbedActions.setTax(tick = Tick(0L), player = player, sequence = 1L, space = space, percent = 51),
          input(sequence = 2L, kind = TestbedActions.SetTax, body = Seq.empty)
        )
      )
      .map(_.outcome) shouldBe List(
      Outcome.Rejected(TestbedRejection.TaxTooHigh),
      Outcome.Rejected(TestbedRejection.Malformed)
    )
  }

  it should "reject actions without a module payload" in {
    val module = TestbedModule(clusters = 1)
    val simulation = create(module)
    val core = InputAction(
      tick = Tick(0L),
      player = player,
      sequence = 1L,
      space = space,
      payload = Payload.Core(CoreAction.Demolish(TileRectangle(origin = TileCoordinate(x = 0, y = 0), width = 1, height = 1)))
    )

    simulation.inspect(space) { view =>
      module.actions.all.map(_.validate(view, core))
    } shouldBe Seq(Some(TestbedRejection.Malformed), Some(TestbedRejection.Malformed), Some(TestbedRejection.Malformed))
  }

  it should "record population milestones" in {
    val module = TestbedModule(clusters = 2, TestbedParameters(milestoneStep = 1))
    val simulation = create(module)
    import module.types.City

    (0 until 60).foreach(_ => simulation.step())

    simulation.inspect(space) { view =>
      val city = entities(view, City).head
      (view.get(City.milestones, city), view.get(City.censusPopulation, city))
    } match {
      case (milestones, residents) =>
        residents should be > 0
        milestones shouldBe residents
    }
  }

  it should "price markets by their stock" in {
    val parameters = TestbedParameters(peddlerCost = Long.MaxValue, priceCap = 15L)
    val module = TestbedModule(clusters = 1, parameters)
    val simulation = create(module)
    import module.types.Market

    val observed = observe(simulation, ticks = 200) { view =>
      val market = entities(view, Market).head
      (view.tick.value - 1L, view.get(Market.stock, market), view.get(Market.price, market))
    }

    observed.head shouldBe (0L, 0L, Fixed.fromInt(parameters.priceBase))
    observed.zip(observed.tail).filter(_._2._1 % parameters.pricingCadence == 0L).foreach { (before, after) =>
      after._3 shouldBe Fixed.ratio(parameters.priceBase, Math.min(before._2, parameters.priceCap).toInt + 1)
    }
    observed.map(_._2).max should be > parameters.priceCap
  }

  it should "found new clusters" in {
    val module = TestbedModule(clusters = 1, TestbedParameters(maxClusters = 2))
    val simulation = create(module)
    import module.types.Farm
    import module.types.Field
    import module.types.Home
    import module.types.Market

    simulation
      .submit(
        Seq(
          TestbedActions.found(tick = Tick(0L), player = player, sequence = 1L, space = space, homes = 0),
          TestbedActions.found(tick = Tick(0L), player = player, sequence = 2L, space = space, homes = 3),
          TestbedActions.found(tick = Tick(0L), player = player, sequence = 3L, space = space, homes = 3),
          input(sequence = 4L, kind = TestbedActions.Found, body = Seq(1, 2))
        )
      )
      .map(_.outcome) shouldBe List(
      Outcome.Rejected(TestbedRejection.Malformed),
      Outcome.Accepted,
      Outcome.Rejected(TestbedRejection.TooManyClusters),
      Outcome.Rejected(TestbedRejection.Malformed)
    )

    simulation.inspect(space)(view => List(Market, Home, Farm, Field).map(view.count)) shouldBe List(2, 18, 8, 8)
  }

  it should "produce the same state for any number of partitions" in {
    def run(partitions: Int): List[String] = {
      val module = TestbedModule(clusters = 3)
      val simulation = create(module, partitions)
      (0 until 300).foreach { tick =>
        if (tick == 40)
          simulation.submit(
            Seq(
              TestbedActions.setTax(tick = Tick(40L), player = player, sequence = 1L, space = space, percent = 20),
              TestbedActions.found(tick = Tick(40L), player = player, sequence = 2L, space = space, homes = 5)
            )
          ): Unit
        simulation.step()
      }
      simulation.inspect(space)(view => snapshot(view, module.entityTypes))
    }

    val expected = run(partitions = 1)

    run(partitions = 4) shouldBe expected
    expected.size should be > 100
  }

  it should "log censuses and harvests" in {
    val written = mutable.ListBuffer.empty[String]
    val sink = new LogSink {
      override def enabled(level: LogLevel): Boolean = level != LogLevel.Trace

      override def write(level: LogLevel, tick: Tick, space: SpaceId, entity: EntityId, message: String): Unit =
        written += s"$level ${tick.value} $message"
    }
    val simulation = Simulation.create(
      module = TestbedModule(clusters = 1),
      seed = 11L,
      spaces = Seq(space),
      settings = SimulationSettings(partitions = 1, wheelSize = 64, initialCapacity = 64, logSink = sink)
    )

    (0 until 60).foreach(_ => simulation.step())

    written.filter(_.startsWith("Info")) shouldBe List("Info 7 census residents=0 tax=0", "Info 57 census residents=8 tax=0")
    written.count(_.startsWith("Debug")) should be > 0
  }

  it should "reject invalid settings" in {
    an[IllegalArgumentException] should be thrownBy TestbedModule(clusters = 0)
    an[IllegalArgumentException] should be thrownBy TestbedModule(clusters = 1, TestbedParameters(homesPerCluster = 0))
  }

  private val space = SpaceId(0)
  private val player = PlayerId(0)

  private def create(module: TestbedModule, partitions: Int = 1): Simulation =
    Simulation.create(
      module = module,
      seed = 11L,
      spaces = Seq(space),
      settings = SimulationSettings(partitions = partitions, wheelSize = 64, initialCapacity = 64)
    )

  private def observe[A](simulation: Simulation, ticks: Int)(read: SystemView => A): List[A] =
    (0 until ticks).map { _ =>
      simulation.step()
      simulation.inspect(space)(read)
    }.toList

  private def entities(view: SystemView, entityType: EntityType): List[EntityId] = {
    val found = mutable.ListBuffer.empty[EntityId]
    view.foreach(entityType)(found += _)
    found.toList
  }

  private def input(sequence: Long, kind: ActionKind, body: Seq[Int]): InputAction =
    InputAction(
      tick = Tick(0L),
      player = player,
      sequence = sequence,
      space = space,
      payload = Payload.Module(kind = kind, target = None, body = IArray.from(body.map(_.toByte)))
    )

  private def snapshot(view: SystemView, types: Seq[EntityType]): List[String] =
    types.toList.flatMap { entityType =>
      entities(view, entityType).map { entity =>
        (s"${entityType.name} ${entity.value}" :: entityType.columns
          .map(column => describe(view = view, column = column, entity = entity))
          .toList).mkString(" ")
      }
    }

  private def describe(view: SystemView, column: Column, entity: EntityId): String =
    column match {
      case column: Column.OfInt      => view.get(column, entity).toString
      case column: Column.OfFixed    => view.get(column, entity).raw.toString
      case column: Column.OfLong     => view.get(column, entity).toString
      case column: Column.OfTick     => view.get(column, entity).value.toString
      case column: Column.OfEntityId => view.get(column, entity).value.toString
      case column: Column.OfBoolean  => view.get(column, entity).toString
    }
}
