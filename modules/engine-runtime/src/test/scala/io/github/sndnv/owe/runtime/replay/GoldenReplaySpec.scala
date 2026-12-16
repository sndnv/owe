package io.github.sndnv.owe.runtime.replay

import com.typesafe.config.ConfigFactory
import io.github.sndnv.owe.api.core.FactionId
import io.github.sndnv.owe.api.core.SpaceId
import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.input.Outcome
import io.github.sndnv.owe.api.log.LogLevel
import io.github.sndnv.owe.api.map.Orientation
import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.game.testbed.TestbedModule
import io.github.sndnv.owe.game.testbed.TestbedParameters
import io.github.sndnv.owe.game.testbed.town.TownModule
import io.github.sndnv.owe.game.testbed.town.TownParameters
import io.github.sndnv.owe.game.testbed.transit.TransitModule
import io.github.sndnv.owe.game.testbed.transit.TransitParameters
import io.github.sndnv.owe.runtime.verification.Divergence
import io.github.sndnv.owe.runtime.verification.Perturbed
import io.github.sndnv.owe.simulation.log.LogSink
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.mutable

class GoldenReplaySpec extends AnyFlatSpec with Matchers {
  import GoldenReplaySpec.CapturingSink

  for {
    golden <- Goldens.all
    partitions <- 1 to 4
    heavyInterval <- Seq(None, Some(7L))
  }
    s"Golden replay [${golden.name}]" should s"match with [$partitions] partitions and heavy mode [${heavyInterval.isDefined}]" in {
      ReplayRunner.run(
        replay = Goldens.load(golden),
        format = golden.format,
        module = () => golden.module(),
        settings = Goldens.settings.copy(partitions = partitions),
        heavyInterval = heavyInterval
      ) shouldBe None
    }

  for (golden <- Goldens.all)
    s"Golden replay [${golden.name}]" should "match its current recording" in {
      val stored = Goldens.load(golden)
      val recorded = golden.record()

      recorded.batches shouldBe stored.batches
      recorded.subsystems shouldBe stored.subsystems
      recorded.checksums shouldBe stored.checksums
      recorded.end shouldBe stored.end
      GoldenReplayRecorder.behaviorOf(recorded) shouldBe GoldenReplayRecorder.behaviorOf(stored)
    }

  "Golden replays" should "fail when the testbed's behavior changes" in {
    val golden = Goldens.testbed.head

    val divergence = ReplayRunner.run(
      replay = Goldens.load(golden),
      format = golden.format,
      module = () => TestbedModule(golden.clusters, TestbedParameters(fieldInterval = 6L)),
      settings = Goldens.settings
    )

    divergence shouldBe Some(Divergence(Tick(2L), Vector("space/0")))
  }

  they should "fail when the town's behavior changes" in {
    val parameters = TownParameters(ConfigFactory.parseResources("testbed-town.conf").getConfig("testbed-town.parameters"))

    val divergence = ReplayRunner.run(
      replay = Goldens.load(Goldens.town),
      format = Goldens.town.format,
      module = () => TownModule(parameters.copy(growThreshold = parameters.growThreshold + 1)),
      settings = Goldens.settings
    )

    divergence shouldBe Some(Divergence(Tick(161L), Vector("entity-type/testbed-town.home", "map/0")))
  }

  they should "fail when the transit's behavior changes" in {
    val parameters =
      TransitParameters(ConfigFactory.parseResources("testbed-transit.conf").getConfig("testbed-transit.parameters"))

    val divergence = ReplayRunner.run(
      replay = Goldens.load(Goldens.transit),
      format = Goldens.transit.format,
      module = () =>
        TransitModule(parameters.copy(roaming = parameters.roaming.copy(shortDistance = parameters.roaming.shortDistance + 1))),
      settings = Goldens.settings
    )

    divergence shouldBe Some(Divergence(Tick(62L), Vector("movement/0")))
  }

  they should "exercise the town's placements, footprint changes, undo and walkers" in {
    val (module, simulation, outcomes) = Goldens.town.run()
    val types = module.types

    val (variants, ledger, harvests, shrineChildren, marketChildren) = simulation.inspect(SpaceId(0)) { view =>
      val homes = Vector.newBuilder[Int]
      view.foreach(types.Home)(home => homes += view.placementOf(home).variant)
      val ledgers = Vector.newBuilder[(Int, Int, Int)]
      view.foreach(types.Ledger) { entity =>
        ledgers += ((
          view.get(types.Ledger.residents, entity),
          view.get(types.Ledger.returned, entity),
          view.get(types.Ledger.celebrations, entity)
        ))
      }
      val farms = Vector.newBuilder[Int]
      view.foreach(types.Farm)(farm => farms += view.get(types.Farm.harvests, farm))
      (
        homes.result().groupBy(identity).view.mapValues(_.size).toVector.sorted,
        ledgers.result(),
        farms.result(),
        view.childrenOf(view.occupant(TileCoordinate(x = 14, y = 17))).size,
        view.childrenOf(view.occupant(TileCoordinate(x = 10, y = 17))).size
      )
    }

    outcomes.map {
      case (tick, Outcome.Partial(skipped)) => (tick, s"Partial(${skipped.size})")
      case (tick, outcome)                  => (tick, outcome.toString)
    } shouldBe Vector(
      (0, "Accepted"),
      (0, "Accepted"),
      (1, "Partial(8)"),
      (2, "Accepted"),
      (2, "Accepted"),
      (2, "Rejected(PlacementBlocked(flat))"),
      (3, "Accepted"),
      (4, "Accepted"),
      (30, "Accepted"),
      (30, "Rejected(NotAHome)"),
      (60, "Accepted"),
      (62, "Accepted"),
      (90, "Partial(1)"),
      (120, "Accepted"),
      (122, "Accepted"),
      (150, "Partial(4)"),
      (152, "Rejected(UndoTargetChanged)"),
      (200, "Accepted")
    )
    variants shouldBe Vector((0, 4), (1, 8), (2, 5))
    ledger shouldBe Vector((16, 66, 2))
    harvests shouldBe Vector(6)
    (shrineChildren, marketChildren) shouldBe (2, 1)
  }

  they should "exercise the borough's orientations, factions, layers, pricing, footprint changes, demolish policies and undo" in {
    val (module, simulation, outcomes) = Goldens.borough.run()

    val summary = simulation.inspect(SpaceId(0)) { view =>
      def at(x: Int, y: Int): EntityId = view.occupant(TileCoordinate(x = x, y = y))
      val gold = mutable.ListBuffer.empty[Long]
      view.foreach(module.Treasury)(treasury => gold += view.get(module.Treasury.gold, treasury))
      val houses = Vector.newBuilder[(Int, Int)]
      view.foreach(module.House)(house => houses += ((view.placementOf(house).origin.x, view.placementOf(house).variant)))
      (
        gold.toList,
        houses.result().sorted,
        view.count(module.Road),
        (view.placementOf(at(10, 18)).orientation, view.placementOf(at(10, 18)).faction),
        (view.placementOf(at(5, 2)).orientation, view.childrenOf(at(5, 2))),
        Seq(at(6, 4), at(4, 2)).map(view.placementOf(_).parent),
        view.childrenOf(at(12, 2)) == Vector(at(13, 2)),
        at(2, 9),
        (view.factionCount(chunk = 1, faction = FactionId(1)), view.factionCount(chunk = 2, faction = FactionId(2)))
      )
    }

    outcomes.map((tick, outcome) => (tick, outcome.toString)) shouldBe Vector(
      (0, "Accepted"),
      (0, "Rejected(PlacementBlocked(free))"),
      (0, "Accepted"),
      (1, "Accepted"),
      (1, "Rejected(PlacementBlocked(soil))"),
      (2, "Accepted"),
      (3, "Accepted"),
      (3, "Accepted"),
      (3, s"Partial(${Vector(TileCoordinate(x = 10, y = 10), TileCoordinate(x = 11, y = 10))})"),
      (5, "Accepted"),
      (6, "Accepted"),
      (7, "Rejected(HasChildren)"),
      (8, "Accepted"),
      (9, "Accepted"),
      (10, "Accepted"),
      (11, "Rejected(Unaffordable)"),
      (12, "Accepted")
    )
    summary shouldBe (
      List(94L),
      Vector((10, 0), (11, 0), (12, 0), (13, 1)),
      16,
      (Orientation.Rotated270, FactionId(2)),
      (Orientation.Rotated90, Vector.empty),
      Seq(EntityId.Empty, EntityId.Empty),
      true,
      EntityId.Empty,
      (1, 1)
    )
  }

  they should "exercise the transit's streets, ramps, docks, walls, hubs, flow fields, roaming, stamps and occupancy" in {
    val (module, simulation, outcomes) = Goldens.transit.run()
    val types = module.types

    val (ledger, storages) = simulation.inspect(SpaceId(0)) { view =>
      val ledgers = Vector.newBuilder[Vector[Int]]
      view.foreach(types.Ledger)(entity => ledgers += (types.Ledger.counts :+ types.Ledger.covered).map(view.get(_, entity)))
      val stock = Vector.newBuilder[(TileCoordinate, Int, Int)]
      view.foreach(types.Storage) { storage =>
        stock += ((
          view.placementOf(storage).origin,
          view.get(types.Storage.visits, storage),
          view.get(types.Storage.deliveries, storage)
        ))
      }
      (ledgers.result(), stock.result())
    }

    outcomes.map((tick, outcome) => (tick, outcome.toString)) shouldBe Vector(
      (0, "Accepted"),
      (1, "Accepted"),
      (2, "Accepted"),
      (3, "Rejected(PlacementBlocked(free))"),
      (40, "Accepted"),
      (70, "Accepted"),
      (95, "Accepted"),
      (150, "Accepted"),
      (180, "Accepted"),
      (220, "Accepted"),
      (260, "Accepted"),
      (300, "Accepted")
    )
    ledger shouldBe Vector(Vector(132, 127, 11, 21, 23, 6, 29, 22, 8))
    storages shouldBe Vector((TileCoordinate(x = 4, y = 9), 86, 5), (TileCoordinate(x = 18, y = 27), 0, 3))
  }

  they should "match with every log level enabled" in {
    val sink = CapturingSink(LogLevel.Trace)

    Goldens.all.foreach { golden =>
      ReplayRunner.run(
        replay = Goldens.load(golden),
        format = golden.format,
        module = () => golden.module(),
        settings = Goldens.settings.copy(logSink = sink)
      ) shouldBe None
    }

    sink.lines.count(_.contains(" census ")) should be > 0
    sink.lines.count(_.contains(" harvest ")) should be > 0
  }

  they should "be rejected after a behavior version change" in {
    val golden = Goldens.testbed.head

    an[IllegalArgumentException] should be thrownBy ReplayRunner.run(
      replay = Goldens.load(golden),
      format = golden.format,
      module = () => Perturbed(base = golden.module(), at = Tick(0L), behavior = Some(2)),
      settings = Goldens.settings
    )
  }
}

object GoldenReplaySpec {
  final class CapturingSink(minimum: LogLevel) extends LogSink {
    val lines: mutable.ListBuffer[String] = mutable.ListBuffer.empty

    override def enabled(level: LogLevel): Boolean = level.ordinal >= minimum.ordinal

    override def write(level: LogLevel, tick: Tick, space: SpaceId, entity: EntityId, message: String): Unit =
      lines += s"$level ${tick.value} ${space.value} ${entity.value} $message"
  }
}
