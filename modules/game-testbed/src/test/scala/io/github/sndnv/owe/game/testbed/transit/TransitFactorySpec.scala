package io.github.sndnv.owe.game.testbed.transit

import com.typesafe.config.ConfigFactory
import io.github.sndnv.owe.api.map.Distance
import io.github.sndnv.owe.api.map.MapSize
import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.api.movement.Movement
import io.github.sndnv.owe.api.movement.PathingSettings
import io.github.sndnv.owe.api.movement.Roaming
import io.github.sndnv.owe.api.movement.Transition
import io.github.sndnv.owe.api.placement.Placement
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class TransitFactorySpec extends AnyFlatSpec with Matchers {
  "The transit's config" should "hold the default parameters" in {
    val parameters = TransitFactorySpec.defaults

    parameters.pathing shouldBe PathingSettings(budget = 48)
    parameters.profiles.map(profile => (profile.name, profile.layers.map(_.layer), profile.maxStep, profile.transitions)) shouldBe
      Vector(
        ("testbed-transit.walking", Vector(TransitLayers.Street.name), 1, Vector.empty),
        (
          "testbed-transit.carting",
          Vector(TransitLayers.Street.name, TransitLayers.Lake.name),
          0,
          Vector(TransitLayers.DockTransition)
        ),
        (
          "testbed-transit.guarding",
          Vector(TransitLayers.Street.name, TransitLayers.Wall.name),
          0,
          Vector(TransitLayers.StairsTransition)
        ),
        ("testbed-transit.crowding", Vector(TransitLayers.Land.name), 1, Vector.empty)
      )
    parameters.profiles(1).layers.head.ramps shouldBe Vector("ramp")
    parameters.transitions shouldBe Vector(
      Transition(
        name = TransitLayers.StairsTransition,
        from = TransitLayers.Street.name,
        to = TransitLayers.Wall.name,
        cost = 512
      ),
      Transition(name = TransitLayers.DockTransition, from = TransitLayers.Street.name, to = TransitLayers.Lake.name, cost = 768)
    )
    parameters.attachment shouldBe Placement.Attachment(
      layer = TransitLayers.Street.name,
      distance = 1,
      metric = Distance.Manhattan
    )
    parameters.roaming shouldBe Roaming(
      layer = TransitLayers.Street.name,
      shortDistance = 12,
      longDistance = 24,
      longWalk = Roaming.LongWalk.OneIn(3),
      directions = Vector(Roaming.Direction.North, Roaming.Direction.East, Roaming.Direction.South, Roaming.Direction.West),
      junctionChoice = Roaming.JunctionChoice.UniformWithoutReverse,
      blockedBy = Vector("gatehouse"),
      extraWalkable = Vector("garden")
    )
    parameters.priest shouldBe TransitParameters.Walker(
      movement = Movement(profile = "testbed-transit.walking", speed = 192, stepWakes = true),
      priority = 3
    )
    parameters.guard shouldBe TransitParameters.Walker(
      movement =
        Movement(profile = "testbed-transit.guarding", speed = 128, occupancy = Some(Movement.Occupancy(blockedLimit = 10))),
      priority = 0
    )
    Seq(parameters.buyer, parameters.cart, parameters.reveler).map(walker => (walker.movement.speed, walker.priority)) shouldBe
      Seq((256, 1), (160, 0), (224, 2))
    (parameters.serviceRange, parameters.serviceWindow, parameters.buyerMaxCost) shouldBe (2, 60L, 100000L)
    (parameters.homeInterval, parameters.templeInterval, parameters.workshopInterval) shouldBe (40L, 30L, 25L)
    (parameters.watchCadence, parameters.watchShift, parameters.watchSize) shouldBe (12L, 3L, 2)
    (parameters.festivalCadence, parameters.festivalOffset, parameters.festivalSize, parameters.censusCadence) shouldBe
      (96L, 90L, 12, 20L)
    (parameters.storageReach, parameters.watchReach, parameters.festivalRange) shouldBe (48, 16, 48)
  }

  it should "reject reaches outside of the largest map" in {
    val defaults = TransitFactorySpec.defaults

    Seq[() => TransitParameters](
      () => defaults.copy(storageReach = -1),
      () => defaults.copy(watchReach = MapSize.MaxDimension + 1),
      () => defaults.copy(festivalRange = Int.MaxValue)
    ).foreach(invalid => an[IllegalArgumentException] should be thrownBy invalid())
    the[IllegalArgumentException] thrownBy defaults.copy(storageReach = -1) should have message
      "requirement failed: Transit reaches must be in [0, 4096] but [-1], [16] and [48] provided"
    noException should be thrownBy defaults.copy(storageReach = 0, watchReach = 0, festivalRange = MapSize.MaxDimension)
  }

  it should "reject numbers that are not integers" in {
    val defaults = ConfigFactory.parseResources("testbed-transit.conf").getConfig("testbed-transit.parameters")

    an[IllegalArgumentException] should be thrownBy TransitParameters(
      ConfigFactory.parseString("watch-size = \"2.5\"").withFallback(defaults)
    )
    an[IllegalArgumentException] should be thrownBy TransitParameters(
      ConfigFactory.parseString("buyer.priority = 1.5").withFallback(defaults)
    )
  }

  "The transit factory" should "build the transit from its config" in {
    val config = ConfigFactory.parseResources("testbed-transit.conf").getConfig("testbed-transit")

    val module = TransitFactory.create(config)

    TransitFactory.id shouldBe TransitModule.Id
    module.id shouldBe TransitModule.Id
    module.pathingSettings shouldBe PathingSettings(budget = 48)
    module.movementLayers.map(_.name) shouldBe Seq(
      "testbed-transit.street",
      "testbed-transit.wall",
      "testbed-transit.land",
      "testbed-transit.lake"
    )
    module.tileLayers.map(_.name) shouldBe Seq("testbed-transit.ground", "testbed-transit.depth", "testbed-transit.served")
    module.entityTypes.map(_.name.stripPrefix("testbed-transit.")) shouldBe Seq(
      "road",
      "ramp",
      "gatehouse",
      "garden",
      "wall",
      "stairs",
      "dock",
      "monument",
      "home",
      "storage",
      "workshop",
      "temple",
      "priest",
      "buyer",
      "cart",
      "guard",
      "reveler",
      "ledger"
    )
  }

  "The transit's layout" should "place every structure on the map by type name" in {
    val module = TransitModule(TransitFactorySpec.defaults)
    val layout = TransitLayout.SingleDistrict

    (layout.structures ++ TransitLayout.Connectors).map(_.entityType).distinct.diff(module.entityTypes.map(_.name)) shouldBe empty
    layout.structures shouldBe TransitLayout.District
    layout.structures.size shouldBe 138
    TransitLayout.Connectors.size shouldBe 35
    layout.size shouldBe MapSize(width = 48, height = 32)
  }

  it should "tile districts joined by connectors" in {
    val single = TransitLayout.SingleDistrict
    val tiled = TransitLayout(columns = 3, rows = 2)
    val district = TransitLayout.District ++ TransitLayout.Connectors

    tiled.size shouldBe MapSize(width = 144, height = 64)
    tiled.structures.size shouldBe 6 * district.size
    tiled.structures.slice(4 * district.size, 5 * district.size) shouldBe district.map { structure =>
      structure.copy(origin = TileCoordinate(x = structure.origin.x + 48, y = structure.origin.y + 32))
    }
    val tiles = for (x <- 0 until 48; y <- 0 until 32) yield TileCoordinate(x = x, y = y)
    tiles.foreach { tile =>
      val shifted = TileCoordinate(x = tile.x + 96, y = tile.y + 32)
      (tiled.height(shifted), tiled.ground(shifted), tiled.depth(shifted)) shouldBe
        (single.height(tile), single.ground(tile), single.depth(tile))
    }
    tiles.map(single.height).distinct.sorted shouldBe Vector(0, 1)
    tiles.map(single.ground).distinct.sorted shouldBe Vector(0, 1, 2)
    tiles.map(single.depth).distinct.sorted shouldBe Vector(0, 1)
  }
}

object TransitFactorySpec {
  val defaults: TransitParameters =
    TransitParameters(ConfigFactory.parseResources("testbed-transit.conf").getConfig("testbed-transit.parameters"))
}
