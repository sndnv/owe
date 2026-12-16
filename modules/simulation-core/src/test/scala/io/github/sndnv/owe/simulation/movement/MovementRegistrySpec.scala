package io.github.sndnv.owe.simulation.movement

import io.github.sndnv.owe.api.entity.EntityContext
import io.github.sndnv.owe.api.entity.EntityType
import io.github.sndnv.owe.api.entity.Phase
import io.github.sndnv.owe.api.entity.WakeRequest
import io.github.sndnv.owe.api.map.Distance
import io.github.sndnv.owe.api.map.Footprint
import io.github.sndnv.owe.api.map.Orientation
import io.github.sndnv.owe.api.map.TileLayer
import io.github.sndnv.owe.api.map.TileLayers
import io.github.sndnv.owe.api.map.TileOffset
import io.github.sndnv.owe.api.movement.CostProfile
import io.github.sndnv.owe.api.movement.Movement
import io.github.sndnv.owe.api.movement.MovementLayer
import io.github.sndnv.owe.api.movement.Transition
import io.github.sndnv.owe.api.placement.Placement
import io.github.sndnv.owe.simulation.map.LayerRegistry
import io.github.sndnv.owe.simulation.store.EntityTypeRegistry
import org.scalactic.source.Position
import org.scalatest.Assertion
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class MovementRegistrySpec extends AnyFlatSpec with Matchers {
  import MovementRegistrySpec.Ground
  import MovementRegistrySpec.Land
  import MovementRegistrySpec.Mooring
  import MovementRegistrySpec.Road
  import MovementRegistrySpec.Unplaced
  import MovementRegistrySpec.Walker
  import MovementRegistrySpec.Water
  import MovementRegistrySpec.attached
  import MovementRegistrySpec.mobile
  import MovementRegistrySpec.placed

  "A MovementRegistry" should "resolve terrain layers, transition layers, surfaces and transitions" in {
    val dock = placed(
      name = "test.dock",
      surfaces = Vector(Placement.Surface(Water.name, "dock"), Placement.Surface(Land.name, "paved")),
      passages = Vector(Placement.Passage(Mooring.name, TileOffset(0, 0)))
    )
    val way = placed(name = "test.way", surfaces = Vector(Placement.Surface(Road.name, "gate")))
    val registry = movement(types = Seq(dock, way, Unplaced))

    registry.terrains shouldBe Vector((0, Ground.terrain), (1, Ground.depth))
    registry.transitionLayers shouldBe Vector((0, 1))
    registry.surfaces shouldBe Vector(Vector(3, 3, 0), Vector(0, 0, 2), Vector(0, 0, 0))
    registry.transitionOf(name = Mooring.name, user = "test") shouldBe 0
    an[IllegalArgumentException] should be thrownBy registry.transitionOf(name = "test.unknown", user = "test")
  }

  it should "reject repeated names" in {
    rejects(movement(layers = Seq(Land, Water, Road, Land)))
    rejects(movement(profiles = Seq(Walker, Walker)))
    rejects(movement(transitions = Seq(Mooring, Mooring)))
  }

  it should "reject more movement layers than the steps of the largest map can address" in {
    val layers = Seq(Land, Water, Road) ++ (3 to 127).map(index => Road.copy(name = s"test.extra$index"))

    noException should be thrownBy movement(layers = layers.dropRight(1))
    the[IllegalArgumentException] thrownBy movement(layers = layers) should have message
      "requirement failed: Modules can declare at most [127] movement layers but [128] provided"
  }

  it should "reject terrain layers that are not registered tile layers" in {
    rejects(movement(tileLayers = LayerRegistry(Seq.empty)))
    rejects(movement(layers = Seq(Land.copy(terrain = Some(MovementRegistrySpec.Other.terrain)))))
  }

  it should "reject transitions between unknown layers" in {
    rejects(movement(transitions = Seq(Mooring.copy(from = "test.sky"))))
    rejects(movement(transitions = Seq(Mooring.copy(to = "test.sky"))))
  }

  it should "reject cost profiles with unknown layers, classes or transitions" in {
    val layer = Walker.layers.head

    rejects(movement(profiles = Seq(Walker.copy(layers = Vector(layer.copy(layer = "test.sky"))))))
    rejects(movement(profiles = Seq(Walker.copy(layers = Vector(layer.copy(weights = Vector(CostProfile.Weight("lava", 1))))))))
    rejects(movement(profiles = Seq(Walker.copy(layers = Vector(layer.copy(ramps = Vector("lava")))))))
    rejects(movement(profiles = Seq(Walker.copy(transitions = Vector("test.unknown")))))
  }

  it should "reject surfaces with unknown layers or classes and passages with unknown transitions" in {
    rejects(movement(types = Seq(placed(name = "test.way", surfaces = Vector(Placement.Surface("test.sky", "road"))))))
    rejects(movement(types = Seq(placed(name = "test.way", surfaces = Vector(Placement.Surface(Road.name, "lava"))))))
    rejects(
      movement(types = Seq(placed(name = "test.dock", passages = Vector(Placement.Passage("test.unknown", TileOffset(0, 0))))))
    )
  }

  it should "resolve the costs of every cost profile on every layer" in {
    val swimmer = CostProfile(
      name = "test.swimmer",
      layers = Vector(
        CostProfile.Layer(
          layer = Water.name,
          weights = Vector(CostProfile.Weight("deep", 4), CostProfile.Weight("shallow", 2)),
          ramps = Vector("dock")
        ),
        CostProfile.Layer(layer = Land.name, weights = Vector(CostProfile.Weight("paved", CostProfile.MaxWeight)))
      ),
      maxStep = 2
    )
    val registry = movement(profiles = Seq(Walker, swimmer))

    registry.gridLayers shouldBe Vector(0, 1)
    registry.costs shouldBe Vector(
      Vector(
        MovementRegistry.Costs(weights = Vector(0, 1, 0, 0), ramps = Vector(false, false, false, true), maxStep = 0),
        MovementRegistry.Costs(weights = Vector(0, 0, 0, 0), ramps = Vector(false, false, false, false), maxStep = 0),
        MovementRegistry.Costs(weights = Vector(0, 0, 0), ramps = Vector(false, false, false), maxStep = 0)
      ),
      Vector(
        MovementRegistry.Costs(
          weights = Vector(0, 0, 0, CostProfile.MaxWeight),
          ramps = Vector(false, false, false, false),
          maxStep = 2
        ),
        MovementRegistry.Costs(weights = Vector(0, 2, 4, 0), ramps = Vector(false, false, false, true), maxStep = 2),
        MovementRegistry.Costs(weights = Vector(0, 0, 0), ramps = Vector(false, false, false), maxStep = 2)
      )
    )
    registry.costs.map(_.map(_.lowest)) shouldBe Vector(Vector(1, 0, 0), Vector(CostProfile.MaxWeight, 2, 0))
  }

  it should "resolve the cost profiles, speeds, step wakes and occupancy of mobile entity types" in {
    val cart = mobile(name = "test.cart", profile = "test.swimmer", speed = 97, stepWakes = true)
    val porter = mobile(name = "test.porter", profile = Walker.name, occupancy = Some(Movement.Occupancy(blockedLimit = 3)))
    val swimmer = Walker.copy(name = "test.swimmer")
    val registry =
      movement(
        profiles = Seq(Walker, swimmer),
        types = Seq(Unplaced, mobile(name = "test.walker", profile = Walker.name), cart, porter)
      )

    registry.mobileProfiles shouldBe Vector(None, Some(0), Some(1), Some(0))
    registry.speeds shouldBe Vector(0, 64, 97, 64)
    registry.stepWakes shouldBe Vector(false, false, true, false)
    registry.occupancies shouldBe Vector(None, None, None, Some(Movement.Occupancy(blockedLimit = 3)))
    registry.profileOf(2) shouldBe 1
    an[IllegalArgumentException] should be thrownBy registry.profileOf(0)
    rejects(movement(types = Seq(mobile(name = "test.cart", profile = "test.unknown"))))
  }

  it should "resolve the cheapest transition each cost profile lists between two layers, in both directions" in {
    val ferry = Transition(name = "test.ferry", from = Water.name, to = Land.name, cost = 100)
    val stairs = Transition(name = "test.stairs", from = Land.name, to = Road.name, cost = 0)
    val ladder = Transition(name = "test.ladder", from = Road.name, to = Land.name, cost = 50)
    val walker = Walker.copy(transitions = Vector(Mooring.name, stairs.name))
    val swimmer = Walker.copy(name = "test.swimmer", transitions = Vector(ladder.name, ferry.name, Mooring.name))
    val registry = movement(profiles = Seq(walker, swimmer), transitions = Seq(Mooring, ferry, stairs, ladder))

    registry.crossings shouldBe Vector(
      Vector(Vector(-1, 256, 0), Vector(256, -1, -1), Vector(0, -1, -1)),
      Vector(Vector(-1, 100, 50), Vector(100, -1, -1), Vector(50, -1, -1))
    )
  }

  it should "resolve attachments to network layers with the margins of their searches" in {
    val house = attached(
      name = "test.house",
      attachment = Placement.Attachment(layer = Road.name, distance = 2, metric = Distance.Chebyshev),
      access = Vector(TileOffset(-1, 0)),
      size = 2
    )
    val shop =
      attached(
        name = "test.shop",
        attachment = Placement.Attachment(layer = Road.name, distance = 1, metric = Distance.Manhattan)
      )
    val well = attached(
      name = "test.well",
      attachment = Placement.Attachment(layer = Road.name, distance = 5, metric = Distance.SquaredEuclidean),
      access = Vector(TileOffset(3, 1))
    )
    val registry = movement(types = Seq(house, shop, well, Unplaced))

    registry.networkLayers shouldBe Vector(2)
    registry.attachments shouldBe Vector(
      Some(MovementRegistry.Reach(layer = 2, distance = 2, metric = Distance.Chebyshev, radius = 2, margin = 3)),
      Some(MovementRegistry.Reach(layer = 2, distance = 1, metric = Distance.Manhattan, radius = 1, margin = 1)),
      Some(MovementRegistry.Reach(layer = 2, distance = 5, metric = Distance.SquaredEuclidean, radius = 2, margin = 5)),
      None
    )
    registry.attachedTypes shouldBe Vector(Vector.empty, Vector.empty, Vector(0, 1, 2))
    Some(registry.reachOf(1)) shouldBe registry.attachments(1)
    an[IllegalArgumentException] should be thrownBy registry.reachOf(3)
  }

  it should "reject attachments to unknown or grid layers" in {
    def reaching(layer: String): EntityType =
      attached(name = "test.house", attachment = Placement.Attachment(layer = layer, distance = 1, metric = Distance.Manhattan))

    rejects(movement(types = Seq(reaching("test.sky"))))
    rejects(movement(types = Seq(reaching(Land.name))))
  }

  private def rejects(build: => MovementRegistry)(using Position): Assertion =
    an[IllegalArgumentException] should be thrownBy build

  private def movement(
    layers: Seq[MovementLayer] = Seq(Land, Water, Road),
    profiles: Seq[CostProfile] = Seq(Walker),
    transitions: Seq[Transition] = Seq(Mooring),
    tileLayers: LayerRegistry = LayerRegistry(Ground.layers),
    types: Seq[EntityType] = Seq(Unplaced)
  ): MovementRegistry =
    MovementRegistry(
      movementLayers = layers,
      costProfiles = profiles,
      moduleTransitions = transitions,
      tileLayers = tileLayers,
      registry = EntityTypeRegistry(types)
    )
}

object MovementRegistrySpec {
  object Ground extends TileLayers {
    val terrain: TileLayer.OfInt = intLayer("test.terrain")
    val depth: TileLayer.OfInt = intLayer("test.depth")
  }

  object Other extends TileLayers {
    val terrain: TileLayer.OfInt = intLayer("test.terrain")
  }

  val Land: MovementLayer = MovementLayer(
    name = "test.land",
    kind = MovementLayer.Kind.Grid,
    classes = Vector("grass", "sand", "paved"),
    terrain = Some(Ground.terrain)
  )
  val Water: MovementLayer = MovementLayer(
    name = "test.water",
    kind = MovementLayer.Kind.Grid,
    classes = Vector("shallow", "deep", "dock"),
    terrain = Some(Ground.depth)
  )
  val Road: MovementLayer = MovementLayer(name = "test.road", kind = MovementLayer.Kind.Network, classes = Vector("road", "gate"))
  val Mooring: Transition = Transition(name = "test.mooring", from = Land.name, to = Water.name, cost = 256)
  val Walker: CostProfile = CostProfile(
    name = "test.walker",
    layers =
      Vector(CostProfile.Layer(layer = Land.name, weights = Vector(CostProfile.Weight("grass", 1)), ramps = Vector("paved"))),
    transitions = Vector(Mooring.name)
  )

  class Typed(typeName: String, typePlacement: Option[Placement])
      extends EntityType(name = typeName, phase = Phase.Terrain, placement = typePlacement) {
    override def update(context: EntityContext.Update): WakeRequest = WakeRequest.Never
  }

  object Unplaced extends Typed("test.unplaced", None)

  class Mobile(typeName: String, profile: String, speed: Int, stepWakes: Boolean, occupancy: Option[Movement.Occupancy])
      extends EntityType(
        name = typeName,
        phase = Phase.Walkers,
        movement = Some(Movement(profile = profile, speed = speed, stepWakes = stepWakes, occupancy = occupancy))
      ) {
    override def update(context: EntityContext.Update): WakeRequest = WakeRequest.Never
  }

  def mobile(
    name: String,
    profile: String,
    speed: Int = 64,
    stepWakes: Boolean = false,
    occupancy: Option[Movement.Occupancy] = None
  ): EntityType =
    Mobile(typeName = name, profile = profile, speed = speed, stepWakes = stepWakes, occupancy = occupancy)

  def placed(
    name: String,
    surfaces: Vector[Placement.Surface] = Vector.empty,
    passages: Vector[Placement.Passage] = Vector.empty
  ): EntityType =
    Typed(
      typeName = name,
      typePlacement = Some(
        Placement(
          variants = Vector(Placement.Variant(footprint = Footprint.rectangle(width = 1, height = 1), passages = passages)),
          surfaces = surfaces
        )
      )
    )

  def attached(
    name: String,
    attachment: Placement.Attachment,
    access: Vector[TileOffset] = Vector.empty,
    size: Int = 1
  ): EntityType =
    Typed(
      typeName = name,
      typePlacement = Some(
        Placement(
          variants = Vector(Placement.Variant(footprint = Footprint.rectangle(width = size, height = size), access = access)),
          orientations = Orientation.values.toVector,
          attachment = Some(attachment)
        )
      )
    )
}
