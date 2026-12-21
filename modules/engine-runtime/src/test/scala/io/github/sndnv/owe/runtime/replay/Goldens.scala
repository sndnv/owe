package io.github.sndnv.owe.runtime.replay

import io.github.sndnv.owe.api.core.FactionId
import io.github.sndnv.owe.api.core.SpaceId
import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.entity.EntityType
import io.github.sndnv.owe.api.input.CoreAction
import io.github.sndnv.owe.api.input.InputAction
import io.github.sndnv.owe.api.input.Outcome
import io.github.sndnv.owe.api.input.Payload
import io.github.sndnv.owe.api.input.PlayerId
import io.github.sndnv.owe.api.input.Routing
import io.github.sndnv.owe.api.map.MapSize
import io.github.sndnv.owe.api.map.Orientation
import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.api.map.TileRectangle
import io.github.sndnv.owe.api.module.GameModule
import io.github.sndnv.owe.api.module.migration.ColumnState
import io.github.sndnv.owe.game.testbed.TestbedActions
import io.github.sndnv.owe.game.testbed.TestbedModule
import io.github.sndnv.owe.game.testbed.town.TownActions
import io.github.sndnv.owe.game.testbed.town.TownFactory
import io.github.sndnv.owe.game.testbed.town.TownModule
import io.github.sndnv.owe.game.testbed.transit.TransitFactory
import io.github.sndnv.owe.game.testbed.transit.TransitLayers
import io.github.sndnv.owe.game.testbed.transit.TransitLayout
import io.github.sndnv.owe.game.testbed.transit.TransitModule
import io.github.sndnv.owe.protocol.replay.Replay
import io.github.sndnv.owe.runtime.config.ModuleLoader
import io.github.sndnv.owe.runtime.save.SaveFormat
import io.github.sndnv.owe.simulation.Simulation
import io.github.sndnv.owe.simulation.SimulationSettings
import io.github.sndnv.owe.simulation.map.MapContent

import scala.collection.immutable.SortedMap
import scala.collection.mutable
import scala.util.Using

object Goldens {
  sealed trait Golden {
    def name: String

    def format: SaveFormat

    def module(): GameModule

    def record(): Replay
  }

  object Golden {
    final case class Testbed(name: String, seed: Long, clusters: Int, spaces: Seq[SpaceId], ticks: Int) extends Golden {
      override val format: SaveFormat = SaveFormat.Current

      override def module(): TestbedModule = TestbedModule(clusters)

      override def record(): Replay = {
        val module = this.module()
        recording(
          module = module,
          format = format,
          seed = seed,
          spaces = spaces,
          maps = SortedMap.empty,
          ticks = ticks
        ) { (simulation, tick) =>
          spaces.flatMap(space => testbedScript(module = module, simulation = simulation, space = space, tick = tick))
        }
      }
    }

    final case class Town(name: String, seed: Long, ticks: Int) extends Golden {
      override lazy val format: SaveFormat =
        SaveFormat.Current.withConfigHash(ModuleLoader.load(TownFactory, overrides = Seq.empty).configHash)

      override def module(): TownModule =
        ModuleLoader.load(TownFactory, overrides = Seq.empty).module match {
          case town: TownModule => town
          case other            => throw IllegalStateException(s"Expected the town module but [${other.id.value}] was loaded")
        }

      override def record(): Replay = {
        val module = this.module()
        recording(
          module = module,
          format = format,
          seed = seed,
          spaces = Seq(townSpace),
          maps = SortedMap(townSpace -> townMap),
          ticks = ticks
        ) { (simulation, tick) =>
          townScript(module = module, simulation = simulation, tick = tick)
        }
      }

      def run(): (TownModule, Simulation, Vector[(Int, Outcome)]) =
        running(module = this.module(), seed = seed, maps = SortedMap(townSpace -> townMap), ticks = ticks)(townScript)
    }

    final case class Transit(name: String, seed: Long, ticks: Int) extends Golden {
      override lazy val format: SaveFormat =
        SaveFormat.Current.withConfigHash(ModuleLoader.load(TransitFactory, overrides = Seq.empty).configHash)

      override def module(): TransitModule =
        ModuleLoader.load(TransitFactory, overrides = Seq.empty).module match {
          case transit: TransitModule => transit
          case other => throw IllegalStateException(s"Expected the transit module but [${other.id.value}] was loaded")
        }

      override def record(): Replay = {
        val module = this.module()
        recording(
          module = module,
          format = format,
          seed = seed,
          spaces = Seq(transitSpace),
          maps = SortedMap(transitSpace -> transitMap),
          ticks = ticks
        ) { (_, tick) =>
          transitScript(module = module, tick = tick)
        }
      }

      def run(): (TransitModule, Simulation, Vector[(Int, Outcome)]) =
        running(module = this.module(), seed = seed, maps = SortedMap(transitSpace -> transitMap), ticks = ticks) {
          (module, _, tick) => transitScript(module = module, tick = tick)
        }
    }

    final case class Borough(name: String, seed: Long, ticks: Int) extends Golden {
      override val format: SaveFormat = SaveFormat.Current

      override def module(): BoroughModule = BoroughModule()

      override def record(): Replay = {
        val module = this.module()
        recording(
          module = module,
          format = format,
          seed = seed,
          spaces = Seq(boroughSpace),
          maps = SortedMap(boroughSpace -> boroughMap),
          ticks = ticks
        ) { (simulation, tick) =>
          boroughScript(module = module, simulation = simulation, tick = tick)
        }
      }

      def run(): (BoroughModule, Simulation, Vector[(Int, Outcome)]) =
        running(module = this.module(), seed = seed, maps = SortedMap(boroughSpace -> boroughMap), ticks = ticks)(
          boroughScript
        )
    }
  }

  val testbed: Seq[Golden.Testbed] = Seq(
    Golden.Testbed(name = "testbed-one-space", seed = 11L, clusters = 3, spaces = Seq(SpaceId(0)), ticks = 600),
    Golden.Testbed(name = "testbed-two-spaces", seed = 23L, clusters = 2, spaces = Seq(SpaceId(0), SpaceId(1)), ticks = 400)
  )

  val town: Golden.Town = Golden.Town(name = "testbed-town", seed = 31L, ticks = 400)

  val borough: Golden.Borough = Golden.Borough(name = "borough", seed = 37L, ticks = 30)

  val transit: Golden.Transit = Golden.Transit(name = "testbed-transit", seed = 41L, ticks = 360)

  val all: Seq[Golden] = testbed ++ Seq(town, borough, transit)

  val settings: SimulationSettings = SimulationSettings(partitions = 1, wheelSize = 64, initialCapacity = 64)

  def load(golden: Golden): Replay =
    Using.resource(getClass.getResourceAsStream(s"/replays/${golden.name}.replay"))(Replay.parseFrom)

  private val townSpace: SpaceId = SpaceId(0)

  private val townMap: MapContent = {
    val size = MapSize(width = 32, height = 32)
    val roads = (0 until 26).toVector.map { x =>
      MapContent.Structure(
        entityType = "testbed-town.road",
        origin = TileCoordinate(x = x, y = 12),
        orientation = Orientation.Rotated0,
        variant = 0,
        faction = FactionId.Empty
      )
    }
    MapContent.generate(size)(tile => if (tile.x >= 24 && tile.y >= 20) (tile.x + tile.y) % 3 else 0).copy(structures = roads)
  }

  private[runtime] val boroughSpace: SpaceId = SpaceId(0)

  private[runtime] val boroughMap: MapContent = {
    val size = MapSize(width = 24, height = 24)
    MapContent
      .flat(size)
      .copy(
        layers = Vector(ColumnState.IntValues("borough.soil", MapContent.rowMajor(size).map(tile => if (tile.x < 16) 1 else 0))),
        structures = Vector(
          MapContent.Structure(
            entityType = "borough.hall",
            origin = TileCoordinate(x = 18, y = 13),
            orientation = Orientation.Rotated90,
            variant = 0,
            faction = FactionId(1)
          ),
          MapContent.Structure(
            entityType = "borough.workshop",
            origin = TileCoordinate(x = 10, y = 18),
            orientation = Orientation.Rotated270,
            variant = 0,
            faction = FactionId(2)
          )
        )
      )
  }

  private[runtime] val transitSpace: SpaceId = SpaceId(0)

  private[runtime] val transitMap: MapContent = {
    val layout = TransitLayout.SingleDistrict
    val tiles = MapContent.rowMajor(layout.size)
    MapContent
      .generate(layout.size)(layout.height)
      .copy(
        layers = Vector(
          ColumnState.IntValues(TransitLayers.ground.name, tiles.map(layout.ground)),
          ColumnState.IntValues(TransitLayers.depth.name, tiles.map(layout.depth))
        ),
        structures = layout.structures.map { structure =>
          MapContent.Structure(
            entityType = structure.entityType,
            origin = structure.origin,
            orientation = Orientation.Rotated0,
            variant = 0,
            faction = FactionId.Empty
          )
        }
      )
  }

  private def running[M <: GameModule](
    module: M,
    seed: Long,
    maps: SortedMap[SpaceId, MapContent],
    ticks: Int
  )(script: (M, Simulation, Int) => Seq[InputAction]): (M, Simulation, Vector[(Int, Outcome)]) = {
    val simulation = Simulation.create(module = module, seed = seed, spaces = maps.keys.toSeq, settings = settings, maps = maps)
    val outcomes = (0 until ticks).toVector.flatMap { tick =>
      val results = simulation.submit(script(module, simulation, tick)).map(result => tick -> result.outcome)
      simulation.step()
      results
    }
    (module, simulation, outcomes)
  }

  private def recording(
    module: GameModule,
    format: SaveFormat,
    seed: Long,
    spaces: Seq[SpaceId],
    maps: SortedMap[SpaceId, MapContent],
    ticks: Int
  )(script: (Simulation, Int) => Seq[InputAction]): Replay = {
    val simulation = Simulation.create(module = module, seed = seed, spaces = spaces, settings = settings, maps = maps)
    val recorder = ReplayRecorder(format = format, simulation = simulation, interval = 1L)
    (0 until ticks).foreach { tick =>
      val inputs = script(simulation, tick)
      if (inputs.nonEmpty) recorder.submitted(inputs, simulation.submit(inputs))
      simulation.step()
      recorder.stepped(simulation)
    }
    recorder.replay(simulation)
  }

  private def testbedScript(module: TestbedModule, simulation: Simulation, space: SpaceId, tick: Int): Seq[InputAction] = {
    val at = Tick(tick.toLong)
    val player = PlayerId(space.value)
    val sequence = tick.toLong
    tick match {
      case 40  => Seq(TestbedActions.setTax(tick = at, player = player, sequence = sequence, space = space, percent = 20))
      case 75  => Seq(TestbedActions.found(tick = at, player = player, sequence = sequence, space = space, homes = 5))
      case 120 =>
        Seq(
          TestbedActions.boost(
            tick = at,
            player = player,
            sequence = sequence,
            space = space,
            farm = first(simulation = simulation, space = space, entityType = module.types.Farm)
          )
        )
      case 150 => Seq(TestbedActions.setTax(tick = at, player = player, sequence = sequence, space = space, percent = 80))
      case 200 =>
        Seq(
          TestbedActions.boost(
            tick = at,
            player = player,
            sequence = sequence,
            space = space,
            farm = first(simulation = simulation, space = space, entityType = module.types.Home)
          )
        )
      case 260 => Seq(TestbedActions.found(tick = at, player = player, sequence = sequence, space = space, homes = 3))
      case 300 => Seq(TestbedActions.setTax(tick = at, player = player, sequence = sequence, space = space, percent = 5))
      case 350 =>
        Seq(
          TestbedActions.boost(
            tick = at,
            player = player,
            sequence = sequence,
            space = space,
            farm = first(simulation = simulation, space = space, entityType = module.types.Farm)
          )
        )
      case _ => Seq.empty
    }
  }

  private def townScript(module: TownModule, simulation: Simulation, tick: Int): Seq[InputAction] = {
    val types = module.types
    val player = PlayerId(0)
    def at(x: Int, y: Int): TileCoordinate = TileCoordinate(x = x, y = y)
    def occupant(x: Int, y: Int): EntityId = simulation.inspect(townSpace)(_.occupant(at(x, y)))
    def core(sequence: Long, action: CoreAction): InputAction =
      InputAction(
        tick = Tick(tick.toLong),
        player = player,
        sequence = sequence,
        space = townSpace,
        payload = Payload.Core(action)
      )
    def celebrate(sequence: Long, home: EntityId): InputAction =
      TownActions.celebrate(tick = Tick(tick.toLong), player = player, sequence = sequence, space = townSpace, home = home)
    tick match {
      case 0 =>
        Seq(
          core(
            0L,
            CoreAction.PlaceLine(entityType = types.Road.name, from = at(5, 13), to = at(5, 25), routing = Routing.Straight)
          ),
          core(
            1L,
            CoreAction.PlaceLine(entityType = types.Road.name, from = at(6, 25), to = at(20, 20), routing = Routing.LShape)
          )
        )
      case 1 =>
        Seq(
          core(
            0L,
            CoreAction.PlaceArea(
              entityType = types.Home.name,
              area = TileRectangle(origin = at(6, 13), width = 10, height = 3)
            )
          )
        )
      case 2 =>
        Seq(
          core(0L, CoreAction.Place(entityType = types.Market.name, origin = at(10, 17), orientation = None)),
          core(1L, CoreAction.Place(entityType = types.Farm.name, origin = at(22, 13), orientation = None)),
          core(2L, CoreAction.Place(entityType = types.Farm.name, origin = at(26, 22), orientation = None))
        )
      case 3 =>
        Seq(
          core(
            0L,
            CoreAction.Place(entityType = types.Shrine.name, origin = at(14, 17), orientation = Some(Orientation.Rotated0))
          )
        )
      case 4 =>
        Seq(
          core(
            0L,
            CoreAction.Place(
              entityType = types.Statue.name,
              origin = at(12, 17),
              orientation = None,
              slot = Some(CoreAction.Slot(occupant(10, 17), 0))
            )
          )
        )
      case 30 => Seq(celebrate(0L, occupant(6, 13)), celebrate(1L, occupant(6, 12)))
      case 60 => Seq(core(0L, CoreAction.Demolish(TileRectangle(origin = at(8, 13), width = 3, height = 2))))
      case 62 => Seq(core(0L, CoreAction.Undo(0L)))
      case 90 =>
        Seq(
          core(
            0L,
            CoreAction.PlaceLine(entityType = types.Road.name, from = at(2, 20), to = at(10, 20), routing = Routing.Straight)
          )
        )
      case 120 => Seq(core(0L, CoreAction.Demolish(TileRectangle(origin = at(14, 17), width = 1, height = 1))))
      case 122 => Seq(core(0L, CoreAction.Undo(0L)))
      case 150 =>
        Seq(
          core(
            0L,
            CoreAction.PlaceArea(
              entityType = types.Home.name,
              area = TileRectangle(origin = at(21, 21), width = 3, height = 4)
            )
          )
        )
      case 152 => Seq(core(0L, CoreAction.Undo(0L)))
      case 200 => Seq(celebrate(0L, occupant(7, 13)))
      case _   => Seq.empty
    }
  }

  private def boroughScript(module: BoroughModule, simulation: Simulation, tick: Int): Seq[InputAction] = {
    val player = PlayerId(0)
    def at(x: Int, y: Int): TileCoordinate = TileCoordinate(x = x, y = y)
    def occupant(x: Int, y: Int): EntityId = simulation.inspect(boroughSpace)(_.occupant(at(x, y)))
    def core(index: Int, action: CoreAction): InputAction =
      InputAction(
        tick = Tick(tick.toLong),
        player = player,
        sequence = tick * 10L + index,
        space = boroughSpace,
        payload = Payload.Core(action)
      )
    def place(
      index: Int,
      entityType: EntityType,
      x: Int,
      y: Int,
      orientation: Option[Orientation] = None,
      slot: Option[CoreAction.Slot] = None
    ): InputAction =
      core(
        index,
        CoreAction.Place(entityType = entityType.name, origin = at(x, y), orientation = orientation, slot = slot)
      )
    tick match {
      case 0 =>
        Seq(
          core(
            0,
            CoreAction.PlaceLine(entityType = module.Road.name, from = at(0, 12), to = at(15, 12), routing = Routing.Straight)
          ),
          core(
            1,
            CoreAction.PlaceLine(entityType = module.Road.name, from = at(14, 14), to = at(23, 14), routing = Routing.Straight)
          ),
          place(index = 2, entityType = module.Statue, x = 2, y = 10)
        )
      case 1 =>
        Seq(
          place(index = 0, entityType = module.Workshop, x = 2, y = 9),
          place(index = 1, entityType = module.Workshop, x = 20, y = 2, orientation = Some(Orientation.Rotated90))
        )
      case 2 => Seq(place(index = 0, entityType = module.Hall, x = 5, y = 2, orientation = Some(Orientation.Rotated90)))
      case 3 =>
        Seq(
          place(index = 0, entityType = module.Statue, x = 6, y = 4, slot = Some(CoreAction.Slot(occupant(5, 2), 0))),
          place(index = 1, entityType = module.Statue, x = 4, y = 2, slot = Some(CoreAction.Slot(occupant(5, 2), 1))),
          core(
            2,
            CoreAction.PlaceArea(
              entityType = module.House.name,
              area = TileRectangle(origin = at(8, 10), width = 4, height = 1)
            )
          )
        )
      case 5 => Seq(place(index = 0, entityType = module.Gate, x = 12, y = 2))
      case 6 =>
        Seq(place(index = 0, entityType = module.Statue, x = 13, y = 2, slot = Some(CoreAction.Slot(occupant(12, 2), 0))))
      case 7  => Seq(core(0, CoreAction.Demolish(TileRectangle(origin = at(12, 2), width = 1, height = 1))))
      case 8  => Seq(core(0, CoreAction.Demolish(TileRectangle(origin = at(5, 2), width = 2, height = 2))))
      case 9  => Seq(core(0, CoreAction.Undo(80L)))
      case 10 => Seq(core(0, CoreAction.Undo(10L)))
      case 11 =>
        Seq(
          core(
            0,
            CoreAction.PlaceArea(entityType = module.Hall.name, area = TileRectangle(origin = at(0, 0), width = 4, height = 2))
          )
        )
      case 12 => Seq(core(0, CoreAction.Undo(32L)))
      case _  => Seq.empty
    }
  }

  private[runtime] def transitScript(module: TransitModule, tick: Int): Seq[InputAction] = {
    val types = module.types
    def at(x: Int, y: Int): TileCoordinate = TileCoordinate(x = x, y = y)
    def tile(x: Int, y: Int): TileRectangle = TileRectangle(origin = at(x, y), width = 1, height = 1)
    def core(action: CoreAction): Seq[InputAction] =
      Seq(
        InputAction(
          tick = Tick(tick.toLong),
          player = PlayerId(0),
          sequence = tick.toLong,
          space = transitSpace,
          payload = Payload.Core(action)
        )
      )
    tick match {
      case 0 =>
        core(CoreAction.PlaceLine(entityType = types.Road.name, from = at(27, 11), to = at(22, 11), routing = Routing.Pathfind))
      case 1  => core(CoreAction.Demolish(tile(30, 8)))
      case 2  => core(CoreAction.Place(entityType = types.Gatehouse.name, origin = at(30, 8), orientation = None))
      case 3  => core(CoreAction.Place(entityType = types.Storage.name, origin = at(4, 9), orientation = None))
      case 40 => core(CoreAction.Demolish(tile(14, 8)))
      case 70 =>
        core(CoreAction.PlaceLine(entityType = types.Road.name, from = at(13, 8), to = at(15, 8), routing = Routing.Pathfind))
      case 95 =>
        core(CoreAction.PlaceLine(entityType = types.Wall.name, from = at(41, 12), to = at(41, 31), routing = Routing.Straight))
      case 150 => core(CoreAction.Demolish(tile(17, 26)))
      case 180 => core(CoreAction.Place(entityType = types.Dock.name, origin = at(17, 26), orientation = None))
      case 220 => core(CoreAction.Demolish(TileRectangle(origin = at(36, 1), width = 2, height = 2)))
      case 260 => core(CoreAction.Demolish(tile(2, 9)))
      case 300 => core(CoreAction.Place(entityType = types.Stairs.name, origin = at(2, 9), orientation = None))
      case _   => Seq.empty
    }
  }

  private def first(simulation: Simulation, space: SpaceId, entityType: EntityType): EntityId = {
    val found = mutable.ListBuffer.empty[EntityId]
    simulation.inspect(space)(_.foreach(entityType)(found += _))
    found.head
  }
}
