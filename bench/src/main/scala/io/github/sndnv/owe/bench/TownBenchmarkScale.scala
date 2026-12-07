package io.github.sndnv.owe.bench

import io.github.sndnv.owe.api.core.FactionId
import io.github.sndnv.owe.api.decay.Decay
import io.github.sndnv.owe.api.effect.AreaEffect
import io.github.sndnv.owe.api.map.MapSize
import io.github.sndnv.owe.api.map.Orientation
import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.api.placement.Condition
import io.github.sndnv.owe.api.placement.Placement
import io.github.sndnv.owe.api.placement.UndoSettings
import io.github.sndnv.owe.game.testbed.town.TownModule
import io.github.sndnv.owe.game.testbed.town.TownParameters
import io.github.sndnv.owe.game.testbed.town.TownTypes
import io.github.sndnv.owe.simulation.map.MapContent

object TownBenchmarkScale {
  val BlockSize: Int = 16

  val Parameters: TownParameters = TownParameters(
    appealRange = 3,
    growThreshold = 3,
    homeCapacity = 4,
    homeInterval = 10L,
    harvestInterval = 70L,
    dispatchCadence = 6L,
    dispatchOffset = 1L,
    walkerSteps = 5,
    walkerStep = 2L,
    visitDecay = Decay.Periodic(cadence = 40L, offset = 0L),
    visitCap = 6,
    surveyCadence = 25L,
    homeConditions = Condition.AllOf(
      conditions = Vector(Condition.Near(types = Vector("testbed-town.road"), distance = 2, label = "road-access"))
    ),
    farmConditions = Condition.AllOf(
      conditions = Vector(
        Condition.Flat(),
        Condition.Near(types = Vector("testbed-town.road"), distance = 1, label = "road-access")
      )
    ),
    roadPartial = Placement.Partial.Skip,
    shrineDemolition = Placement.Demolition.Cascade,
    homeEffects = Vector(AreaEffect.Contribution(effect = "testbed-town.appeal", parameters = Vector(-1, 1))),
    marketEffects = Vector(AreaEffect.Contribution(effect = "testbed-town.appeal", parameters = Vector(-2, 3))),
    statueEffects = Vector(AreaEffect.Contribution(effect = "testbed-town.appeal", parameters = Vector(4, -1))),
    undo = UndoSettings(window = 5L, depth = 4)
  )

  def module(): TownModule = TownModule(parameters = Parameters)

  def blocksPerSide(scale: Int): Int = Math.round(10.0 * Math.sqrt(scale.toDouble)).toInt

  def band(blocks: Int): Int = blocks * BlockSize

  def map(types: TownTypes, blocks: Int): MapContent = {
    val size = MapSize(width = blocks * BlockSize, height = (blocks + 1) * BlockSize)
    val block = Vector.tabulate(BlockSize)(x => (types.Road.name, x, 0)) ++
      Vector.tabulate(BlockSize - 1)(y => (types.Road.name, 0, y + 1)) ++
      Vector(2, 3, 5, 6, 8, 9).map(x => (types.Home.name, x, 1)) ++
      Vector(3, 5, 7, 9, 11, 13).map(y => (types.Home.name, 1, y)) ++
      Vector((types.Market.name, 4, 4), (types.Shrine.name, 10, 4), (types.Farm.name, 12, 1))
    val blocksStructures = for {
      blockY <- 0 until blocks
      blockX <- 0 until blocks
      (entityType, x, y) <- block
    } yield structure(entityType = entityType, x = blockX * BlockSize + x, y = blockY * BlockSize + y)
    val bandRoads = (0 until size.width).map(x => structure(entityType = types.Road.name, x = x, y = band(blocks)))
    MapContent.flat(size = size).copy(structures = (blocksStructures ++ bandRoads).toVector)
  }

  private def structure(entityType: String, x: Int, y: Int): MapContent.Structure =
    MapContent.Structure(
      entityType = entityType,
      origin = TileCoordinate(x = x, y = y),
      orientation = Orientation.Rotated0,
      variant = 0,
      faction = FactionId.Empty
    )
}
