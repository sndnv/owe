package io.github.sndnv.owe.simulation

import io.github.sndnv.owe.api.core.FactionId
import io.github.sndnv.owe.api.core.SpaceId
import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.effect.AreaEffect
import io.github.sndnv.owe.api.entity.EntityContext
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.entity.EntityType
import io.github.sndnv.owe.api.entity.Phase
import io.github.sndnv.owe.api.entity.WakeRequest
import io.github.sndnv.owe.api.entity.column.Column
import io.github.sndnv.owe.api.event.EventHandler
import io.github.sndnv.owe.api.input.ActionHandler
import io.github.sndnv.owe.api.input.CoreAction
import io.github.sndnv.owe.api.input.InputAction
import io.github.sndnv.owe.api.input.Outcome
import io.github.sndnv.owe.api.input.Payload
import io.github.sndnv.owe.api.input.PlayerId
import io.github.sndnv.owe.api.input.Routing
import io.github.sndnv.owe.api.map.Distance
import io.github.sndnv.owe.api.map.Footprint
import io.github.sndnv.owe.api.map.MapSize
import io.github.sndnv.owe.api.map.Orientation
import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.api.map.TileLayer
import io.github.sndnv.owe.api.map.TileRectangle
import io.github.sndnv.owe.api.module.EngineApi
import io.github.sndnv.owe.api.module.GameModule
import io.github.sndnv.owe.api.module.ModuleId
import io.github.sndnv.owe.api.module.migration.ModuleMigration
import io.github.sndnv.owe.api.movement.CostProfile
import io.github.sndnv.owe.api.movement.Goal
import io.github.sndnv.owe.api.movement.Location
import io.github.sndnv.owe.api.movement.Movement
import io.github.sndnv.owe.api.movement.MovementLayer
import io.github.sndnv.owe.api.movement.MovementStatus
import io.github.sndnv.owe.api.movement.PathingSettings
import io.github.sndnv.owe.api.movement.Position
import io.github.sndnv.owe.api.movement.Roaming
import io.github.sndnv.owe.api.movement.Segment
import io.github.sndnv.owe.api.movement.Transition
import io.github.sndnv.owe.api.placement.Placement
import io.github.sndnv.owe.api.placement.PlacementCondition
import io.github.sndnv.owe.api.placement.PlacementHandler
import io.github.sndnv.owe.api.placement.UndoSettings
import io.github.sndnv.owe.api.random.RandomPurpose
import io.github.sndnv.owe.api.system.SimulationSystem
import io.github.sndnv.owe.api.system.SystemStage
import io.github.sndnv.owe.api.system.SystemView
import io.github.sndnv.owe.simulation.map.MapContent
import io.github.sndnv.owe.simulation.random.PhiloxRandomStream
import io.github.sndnv.owe.simulation.tick.TraceEvent
import io.github.sndnv.owe.simulation.tick.TracingSpec
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.immutable.SortedMap
import scala.util.Random

class SimulationRoamingSpec extends AnyFlatSpec with Matchers {
  import SimulationRoamingSpec.Hawkers
  import SimulationRoamingSpec.Kind
  import SimulationRoamingSpec.Layout
  import SimulationRoamingSpec.Plan
  import SimulationRoamingSpec.Spawn
  import SimulationRoamingSpec.Street
  import SimulationRoamingSpec.Walker
  import SimulationRoamingSpec.mapSize
  import SimulationRoamingSpec.roaming

  "A Simulation" should "roam a straight road to its distance, turning back at dead ends, then walk home and wake the walker" in {
    val simulation = create(
      module = Hawkers(
        layout = Layout(roads = (2 to 8).toVector.map(_ -> 5), stalls = Vector(5 -> 4)),
        spawns = Vector(Spawn(kind = Kind.Hawker, x = 5, y = 5, home = 5 -> 4)),
        speed = 128
      )
    )
    val roamed = Vector(5, 6, 7, 8, 7, 6, 5, 4, 3, 2).map(x => TileCoordinate(x = x, y = 5))
    val homeward = Vector(2, 3, 4, 5).map(x => TileCoordinate(x = x, y = 5))
    val expected = (0 to 24).toVector.map { tick =>
      val (tiles, done, status) =
        if (tick < 18) (roamed, tick, MovementStatus.Roaming)
        else (homeward, tick - 18, if (tick == 24) MovementStatus.Arrived else MovementStatus.Moving)
      val from = tiles(done / 2)
      val to = if (status == MovementStatus.Arrived) from else tiles(done / 2 + 1)
      val progress = done % 2 * 128
      (
        from,
        status,
        progress,
        Option.when(tick < 18)(9 - tick / 2),
        Position(layer = Street.name, x = from.x * 256 + 128 + (to.x - from.x) * progress, y = from.y * 256 + 128)
      )
    }
    val stall = placedOf(simulation, "hawkers.stall").head
    var segment = Option.empty[Segment]

    val observed = (0 to 24).toVector.map { tick =>
      simulation.step()
      val (walker, entry) = entriesOf(simulation).head
      if (tick == 3) segment = simulation.inspect(SpaceId(0))(_.segmentOf(walker))
      (
        tileOf(entry.location),
        entry.status,
        entry.progress,
        entry.roam.map(_.remaining),
        simulation.inspect(SpaceId(0))(_.positionOf(walker))
      )
    }

    observed shouldBe expected
    segment shouldBe Some(
      Segment(
        from = Location(layer = Street.name, tile = TileCoordinate(x = 6, y = 5)),
        to = Location(layer = Street.name, tile = TileCoordinate(x = 7, y = 5)),
        start = Tick(2L),
        end = Tick(4L)
      )
    )
    val (walker, entry) = entriesOf(simulation).head
    (entry.goal, entry.walks, entry.priority) shouldBe (Some(Goal.ToEntity(stall)), 1, 3)
    runsOf(simulation, walker) shouldBe (3, 24L)
  }

  it should "draw junction branches from the roam-junction stream, with or without turning back" in {
    val layout = Layout(roads = ((2 to 12).map(_ -> 5) ++ (1 to 4).map(7 -> _)).toVector, stalls = Vector(3 -> 6))
    val north = TileCoordinate(x = 7, y = 4)
    val east = TileCoordinate(x = 8, y = 5)
    val west = TileCoordinate(x = 6, y = 5)
    def branches(choice: Roaming.JunctionChoice, choices: Vector[TileCoordinate]): Vector[TileCoordinate] =
      (0 until 16).toVector.map { seed =>
        val simulation = create(
          module = Hawkers(
            layout = layout,
            spawns = Vector(Spawn(kind = Kind.Hawker, x = 3, y = 5, home = 3 -> 6)),
            roaming = roaming.copy(junctionChoice = choice)
          ),
          seed = seed.toLong
        )
        (0 to 4).foreach(_ => simulation.step())
        val (walker, entry) = entriesOf(simulation).head
        val draw = PhiloxRandomStream(
          seed = seed.toLong,
          tick = Tick(4L),
          subject = walker.value,
          stage = 3,
          purpose = RandomPurpose("roam-junction")
        ).nextInt(choices.size)

        tileOf(entry.location) shouldBe TileCoordinate(x = 7, y = 5)
        tileOf(entry.path(1)) shouldBe choices(draw)
        choices(draw)
      }

    branches(choice = Roaming.JunctionChoice.UniformWithoutReverse, choices = Vector(north, east)).toSet shouldBe
      Set(north, east)
    branches(choice = Roaming.JunctionChoice.Uniform, choices = Vector(north, east, west)).toSet shouldBe
      Set(north, east, west)
  }

  it should "never choose on straight roads, at bends or where classes change" in {
    val layout = Layout(
      roads = ((2 to 6).map(_ -> 5) ++ (8 to 10).map(_ -> 5) ++ Vector(10 -> 4, 10 -> 3)).toVector,
      gatehouses = Vector(7 -> 5),
      stalls = Vector(3 -> 6)
    )
    val walked = (0 until 8).toVector.map { seed =>
      val simulation = create(
        module = Hawkers(
          layout = layout,
          spawns = Vector(Spawn(kind = Kind.Hawker, x = 3, y = 5, home = 3 -> 6)),
          roaming = roaming.copy(
            shortDistance = 10,
            longDistance = 10,
            junctionChoice = Roaming.JunctionChoice.Uniform,
            blockedBy = Vector.empty
          )
        ),
        seed = seed.toLong
      )
      simulation.step()
      (1 to 10).toVector.map { _ =>
        simulation.step()
        tileOf(entriesOf(simulation).head._2.location)
      }
    }

    walked.distinct shouldBe Vector(
      Vector((4, 5), (5, 5), (6, 5), (7, 5), (8, 5), (9, 5), (10, 5), (10, 4), (10, 3), (10, 4)).map((x, y) =>
        TileCoordinate(x = x, y = y)
      )
    )
  }

  it should "turn roamers back at gatehouses that buyers pass, let them cross gardens that buyers cannot, and walk home like buyers" in {
    val top = (2 to 14).map(_ -> 2)
    val bottom = (2 to 14).map(_ -> 6)
    val sides = (3 to 5).flatMap(y => Vector(2 -> y, 14 -> y))
    val simulation = create(
      module = Hawkers(
        layout = Layout(
          roads = (top ++ bottom ++ sides).filterNot(tile => tile == (8 -> 2) || tile == (8 -> 6)).toVector,
          gatehouses = Vector(8 -> 2),
          gardens = Vector(8 -> 6),
          stalls = Vector(5 -> 1, 5 -> 7)
        ),
        spawns = Vector(
          Spawn(kind = Kind.Hawker, x = 5, y = 6, home = 5 -> 7),
          Spawn(kind = Kind.Hawker, x = 5, y = 2, home = 5 -> 1),
          Spawn(kind = Kind.Buyer, x = 11, y = 2, home = 5 -> 1)
        ),
        roaming = roaming.copy(shortDistance = 6, longDistance = 6, directions = Vector(Roaming.Direction.East))
      )
    )
    def tiles(points: (Int, Int)*): Vector[TileCoordinate] = points.toVector.map((x, y) => TileCoordinate(x = x, y = y))
    val history = (0 to 32).toVector.map { _ =>
      simulation.step()
      entriesOf(simulation).values.toVector
    }
    val walkers = history.head.map(_.entity)
    val below = walkers(0)
    val above = walkers(1)
    val buyer = walkers(2)
    def track(walker: EntityId, ticks: Range): Vector[TileCoordinate] =
      ticks.toVector.map(tick => tileOf(history(tick).find(_.entity == walker).getOrElse(fail("No entry")).location))
    def entryAt(walker: EntityId, tick: Int): SimulationState.MovementEntry =
      history(tick).find(_.entity == walker).getOrElse(fail("No entry"))

    track(walker = below, ticks = 1 to 6) shouldBe tiles((6, 6), (7, 6), (8, 6), (9, 6), (10, 6), (11, 6))
    (1 to 5).map(entryAt(below, _).status).distinct shouldBe Vector(MovementStatus.Roaming)
    entryAt(below, 6).path.map(tileOf) shouldBe tiles(
      (11, 6),
      (12, 6),
      (13, 6),
      (14, 6),
      (14, 5),
      (14, 4),
      (14, 3),
      (14, 2),
      (13, 2),
      (12, 2),
      (11, 2),
      (10, 2),
      (9, 2),
      (8, 2),
      (7, 2),
      (6, 2),
      (5, 2),
      (4, 2),
      (3, 2),
      (2, 2),
      (2, 3),
      (2, 4),
      (2, 5),
      (2, 6),
      (3, 6),
      (4, 6),
      (5, 6)
    )
    (entryAt(below, 32).status, tileOf(entryAt(below, 32).location)) shouldBe (
      MovementStatus.Arrived,
      TileCoordinate(x = 5, y = 6)
    )

    track(walker = above, ticks = 1 to 6) shouldBe tiles((6, 2), (7, 2), (6, 2), (5, 2), (4, 2), (3, 2))
    entryAt(above, 6).path.map(tileOf) shouldBe tiles((3, 2), (4, 2), (5, 2))
    (entryAt(above, 8).status, tileOf(entryAt(above, 8).location)) shouldBe (MovementStatus.Arrived, TileCoordinate(x = 5, y = 2))

    entryAt(buyer, 0).path.map(tileOf) shouldBe tiles((11, 2), (10, 2), (9, 2), (8, 2), (7, 2), (6, 2), (5, 2))
    entryAt(buyer, 6).status shouldBe MovementStatus.Arrived
  }

  it should "make every n-th walk long, or one walk in n as the roam-walk stream draws" in {
    def walks(longWalk: Roaming.LongWalk, seed: Long, ticks: Int): (EntityId, Vector[(Long, Int, Int)]) = {
      val simulation = create(
        module = Hawkers(
          layout = Layout(roads = (2 to 20).toVector.map(_ -> 5), stalls = Vector(2 -> 6)),
          spawns = Vector(Spawn(kind = Kind.Hawker, x = 2, y = 5, home = 2 -> 6)),
          roaming = roaming.copy(
            shortDistance = 2,
            longDistance = 5,
            longWalk = longWalk,
            directions = Vector(Roaming.Direction.East)
          ),
          again = true
        ),
        seed = seed
      )
      val started = (0 until ticks).toVector.flatMap { tick =>
        val before = entriesOf(simulation).head._2.walks
        simulation.step()
        val entry = entriesOf(simulation).head._2
        Option.when(entry.walks != before)((tick.toLong, entry.walks, entry.roam.map(_.remaining).getOrElse(0)))
      }
      (entriesOf(simulation).head._1, started)
    }

    walks(longWalk = Roaming.LongWalk.Every(3), seed = 7L, ticks = 30)._2 shouldBe
      Vector((0L, 1, 2), (4L, 2, 2), (8L, 3, 5), (18L, 4, 2), (22L, 5, 2), (26L, 6, 5))
    val drawn = Vector(1L, 2L, 3L).flatMap { seed =>
      val (walker, started) = walks(longWalk = Roaming.LongWalk.OneIn(3), seed = seed, ticks = 40)
      started.map { (tick, _, remaining) =>
        val long = PhiloxRandomStream(
          seed = seed,
          tick = Tick(tick),
          subject = walker.value,
          stage = 3,
          purpose = RandomPurpose("roam-walk")
        ).nextInt(3) == 0
        remaining shouldBe (if (long) 5 else 2)
        remaining
      }
    }
    drawn.toSet shouldBe Set(2, 5)
  }

  it should "set off in the first direction it can walk, fail with a wake when there is none and follow the last request" in {
    val layout = Layout(roads = (2 to 8).toVector.map(_ -> 5) :+ (12 -> 9), stalls = Vector(5 -> 4, 12 -> 10))
    val spawns = Vector(
      Spawn(kind = Kind.Hawker, x = 2, y = 5, home = 5 -> 4),
      Spawn(kind = Kind.Hawker, x = 12, y = 9, home = 12 -> 10)
    )
    val directed = roaming.copy(directions = Vector(Roaming.Direction.North, Roaming.Direction.West, Roaming.Direction.East))
    val simulation = create(module = Hawkers(layout = layout, spawns = spawns, roaming = directed))
    val stalls = placedOf(simulation, "hawkers.stall")
    simulation.step()
    val walkers = entriesOf(simulation).keys.toVector
    val walking = walkers(0)
    val stranded = walkers(1)

    entriesOf(simulation).values.toVector.map(entry =>
      (entry.status, entry.path.map(tileOf), entry.walks, entry.roam.isDefined, entry.goal)
    ) shouldBe Vector(
      (
        MovementStatus.Roaming,
        Vector(TileCoordinate(x = 2, y = 5), TileCoordinate(x = 3, y = 5)),
        1,
        true,
        Some(Goal.ToEntity(stalls(0)))
      ),
      (MovementStatus.Failed, Vector.empty, 1, false, Some(Goal.ToEntity(stalls(1))))
    )
    simulation.step()
    (runsOf(simulation, walking), runsOf(simulation, stranded)) shouldBe ((1, 0L), (2, 1L))

    def planned(plan: Plan): SimulationState.MovementEntry = {
      val single = create(module = Hawkers(layout = layout, spawns = spawns.take(1), plan = plan))
      single.step()
      entriesOf(single).head._2
    }
    planned(Plan.RouteThenRoam).status shouldBe MovementStatus.Roaming
    val routed = planned(Plan.RoamThenRoute)
    (routed.status, routed.goal, routed.walks, routed.roam) shouldBe (
      MovementStatus.Moving,
      Some(Goal.ToTile(layer = Street.name, tile = TileCoordinate(x = 8, y = 5))),
      1,
      None
    )
  }

  it should "trace a roam that fails to start as a wake in the tick it fails" in {
    val layout = Layout(roads = (2 to 8).toVector.map(_ -> 5) :+ (12 -> 9), stalls = Vector(5 -> 4, 12 -> 10))
    val spawns = Vector(
      Spawn(kind = Kind.Hawker, x = 2, y = 5, home = 5 -> 4),
      Spawn(kind = Kind.Hawker, x = 12, y = 9, home = 12 -> 10)
    )
    val directed = roaming.copy(directions = Vector(Roaming.Direction.North, Roaming.Direction.West, Roaming.Direction.East))
    val simulation = create(module = Hawkers(layout = layout, spawns = spawns, roaming = directed))
    val recorder = TracingSpec.Recorder(TracingSpec.everyone(entities = 32))
    simulation.step(recorder)
    val stranded = entriesOf(simulation).keys.toVector(1)

    recorder.events.filter(_._2.reason.contains(TraceEvent.Reason.Failed)) shouldBe Vector(
      0L -> TraceEvent(entity = stranded, kind = TraceEvent.Kind.Wake, reason = Some(TraceEvent.Reason.Failed))
    )
  }

  it should "stop roamers on tiles they may not walk, when boxed in, and when their home is gone at the end of their walk" in {
    val simulation = create(
      module = Hawkers(
        layout = Layout(
          roads = ((2 to 10).map(_ -> 5) ++ (2 to 6).map(_ -> 8) ++ (12 to 20).map(_ -> 10)).toVector,
          stalls = Vector(3 -> 4, 2 -> 9, 13 -> 11)
        ),
        spawns = Vector(
          Spawn(kind = Kind.Hawker, x = 3, y = 5, home = 3 -> 4),
          Spawn(kind = Kind.Hawker, x = 8, y = 5, home = 3 -> 4),
          Spawn(kind = Kind.Hawker, x = 3, y = 8, home = 2 -> 9),
          Spawn(kind = Kind.Hawker, x = 13, y = 10, home = 13 -> 11)
        ),
        speed = 128,
        heights = Vector((1L, 4 -> 8, 1))
      )
    )
    val home = placedOf(simulation, "hawkers.stall").last
    val walkers = entriesOf(simulation).keys.toVector
    val blocked = walkers(0)
    val demolished = walkers(1)
    val boxed = walkers(2)
    val homeless = walkers(3)
    def entryOf(walker: EntityId): SimulationState.MovementEntry = entriesOf(simulation)(walker)

    (0 until 3).foreach(_ => simulation.step())
    submit(
      simulation,
      demolish(x = 5, y = 5),
      CoreAction.Place(entityType = "hawkers.gatehouse", origin = TileCoordinate(x = 5, y = 5), orientation = None),
      demolish(x = 9, y = 5),
      demolish(x = 13, y = 11)
    ) shouldBe Vector.fill(4)(Outcome.Accepted)
    simulation.step()

    (entryOf(demolished).status, tileOf(entryOf(demolished).location), entryOf(demolished).roam) shouldBe
      (MovementStatus.RoadLost, TileCoordinate(x = 9, y = 5), None)
    (entryOf(boxed).status, tileOf(entryOf(boxed).location), runsOf(simulation, boxed)) shouldBe
      (MovementStatus.Failed, TileCoordinate(x = 4, y = 8), (2, 2L))
    entryOf(blocked).status shouldBe MovementStatus.Roaming
    simulation.step()
    (entryOf(blocked).status, tileOf(entryOf(blocked).location), entryOf(blocked).roam, runsOf(simulation, blocked)) shouldBe
      (MovementStatus.RoadLost, TileCoordinate(x = 5, y = 5), None, (2, 4L))

    (5 to 17).foreach(_ => simulation.step())
    entryOf(homeless).status shouldBe MovementStatus.Roaming
    simulation.step()
    (entryOf(homeless).status, tileOf(entryOf(homeless).location), entryOf(homeless).goal) shouldBe
      (MovementStatus.GoalLost, TileCoordinate(x = 18, y = 10), Some(Goal.ToEntity(home)))
  }

  it should "roam identically after restores and for every partition count while the streets change" in {
    val continuous = create(module = bustling(), partitions = 2)
    var restored = create(module = bustling(), partitions = 2)
    val random = Random(31L)
    var statistics = Map("roaming" -> 0, "home" -> 0, "again" -> 0, "lost" -> 0, "failed" -> 0, "goal" -> 0)
    def count(key: String): Unit = statistics = statistics.updated(key, statistics(key) + 1)
    var walked = SortedMap.empty[EntityId, Int]

    (0 until 50).foreach { tick =>
      if (tick % 7 == 0) restored = Simulation.restore(module = bustling(), state = restored.snapshot(), settings = settings(3))
      val actions = churnAction(random = random, tick = tick, simulation = continuous)
      submit(restored, actions*) shouldBe submit(continuous, actions*)
      continuous.step()
      restored.step()

      withClue(s"tick [$tick]: ") {
        restored.snapshot() shouldBe continuous.snapshot()
      }
      entriesOf(continuous).values.filter(_.walks > 0).foreach { entry =>
        if (walked.get(entry.entity).exists(_ < entry.walks)) count("again")
        walked = walked.updated(entry.entity, entry.walks)
        entry.status match {
          case MovementStatus.Roaming  => count("roaming")
          case MovementStatus.Moving   => count("home")
          case MovementStatus.RoadLost => count("lost")
          case MovementStatus.Failed   => count("failed")
          case MovementStatus.GoalLost => count("goal")
          case _                       => ()
        }
      }
    }

    withClue(s"statistics [$statistics]: ") {
      statistics.values.foreach(_ should be > 0)
    }
    (1 to 4).map(churned).distinct.size shouldBe 1
  }

  it should "reject roams the walker cannot make" in {
    val simulation = create(
      module = Hawkers(
        layout = Layout(roads = (2 to 8).toVector.map(_ -> 5), stalls = Vector(5 -> 4)),
        spawns = Vector(Spawn(kind = Kind.Hawker, x = 5, y = 5, home = 5 -> 4)),
        roaming = roaming.copy(blockedBy = Vector("moat"))
      )
    )

    an[IllegalArgumentException] should be thrownBy simulation.step()
  }

  private def bustling(): Hawkers = {
    val network = (Vector(2, 6, 10).flatMap(y => (1 to 22).map(x => x -> y)) ++
      Vector(2, 12, 21).flatMap(x => (3 to 9).filter(_ != 6).map(y => x -> y))).sorted
    val gatehouses = Vector(7 -> 6, 16 -> 2)
    val gardens = Vector(12 -> 4, 5 -> 10, 9 -> 1)
    Hawkers(
      layout = Layout(
        roads = network.filterNot(tile => gatehouses.contains(tile) || gardens.contains(tile)) ++ Vector(8 -> 0, 9 -> 0, 10 -> 0),
        gatehouses = gatehouses,
        gardens = gardens,
        stalls = Vector(5 -> 1, 17 -> 7, 12 -> 11, 3 -> 3)
      ),
      spawns = Vector(
        Spawn(kind = Kind.Hawker, x = 8, y = 0, home = 5 -> 1),
        Spawn(kind = Kind.Hawker, x = 5, y = 2, home = 5 -> 1),
        Spawn(kind = Kind.Hawker, x = 17, y = 6, home = 17 -> 7),
        Spawn(kind = Kind.Hawker, x = 12, y = 10, home = 12 -> 11),
        Spawn(kind = Kind.Buyer, x = 3, y = 2, home = 17 -> 7)
      ),
      roaming = roaming.copy(
        shortDistance = 3,
        longDistance = 6,
        longWalk = Roaming.LongWalk.OneIn(3),
        directions = Roaming.Direction.values.toVector
      ),
      again = true,
      churn = true
    )
  }

  private def churnAction(random: Random, tick: Int, simulation: Simulation): Vector[CoreAction] = {
    def tile(): TileCoordinate = TileCoordinate(x = random.nextInt(mapSize.width), y = random.nextInt(mapSize.height))
    def pick[A](found: Vector[A]): Option[A] = Option.when(found.nonEmpty)(found(random.nextInt(found.size)))
    val roamers = entriesOf(simulation).values.filter(_.status == MovementStatus.Roaming).toVector
    def near(steps: SimulationState.MovementEntry => Int): TileCoordinate =
      pick(roamers).map(entry => tileOf(steps(entry))).getOrElse(tile())
    tick % 12 match {
      case 2 => Vector(demolish(near(_.path(1))))
      case 4 =>
        val stall = pick(placedOf(simulation, "hawkers.stall"))
          .map(found => simulation.inspect(SpaceId(0))(_.placementOf(found).origin))
          .getOrElse(tile())
        Vector(demolish(stall))
      case 11             => Vector(demolish(near(_.location)))
      case 3 | 5 | 8 | 10 =>
        Vector(
          CoreAction.Place(
            entityType = Vector("hawkers.gatehouse", "hawkers.garden", "hawkers.stall")(random.nextInt(3)),
            origin = tile(),
            orientation = None
          )
        )
      case _ => Vector(CoreAction.PlaceLine(entityType = "hawkers.road", from = tile(), to = tile(), routing = Routing.LShape))
    }
  }

  private def churned(partitions: Int): SimulationState = {
    val simulation = create(module = bustling(), partitions = partitions)
    val random = Random(31L)
    (0 until 50).foreach { tick =>
      submit(simulation, churnAction(random = random, tick = tick, simulation = simulation)*): Unit
      simulation.step()
    }
    simulation.snapshot()
  }

  private def runsOf(simulation: Simulation, walker: EntityId): (Int, Long) =
    simulation.inspect(SpaceId(0)) { view =>
      view.typeOf(walker) match {
        case found: Walker => (view.get(found.updates, walker), view.get(found.lastRun, walker))
        case other         => fail(s"Entity [${walker.value}] has the unexpected type [${other.name}]")
      }
    }

  private def tileOf(step: Int): TileCoordinate =
    TileCoordinate(x = step % mapSize.width, y = step / mapSize.width)

  private def placedOf(simulation: Simulation, name: String): Vector[EntityId] =
    simulation.inspect(SpaceId(0)) { view =>
      val found = Vector.newBuilder[EntityId]
      simulation.module.entityTypes.filter(_.name == name).foreach(entityType => view.foreach(entityType)(found += _))
      found.result().sorted
    }

  private def demolish(x: Int, y: Int): CoreAction =
    demolish(TileCoordinate(x = x, y = y))

  private def demolish(tile: TileCoordinate): CoreAction =
    CoreAction.Demolish(TileRectangle(origin = tile, width = 1, height = 1))

  private def submit(simulation: Simulation, actions: CoreAction*): Vector[Outcome] =
    simulation
      .submit(actions.zipWithIndex.map { (action, sequence) =>
        InputAction(
          tick = simulation.tick,
          player = PlayerId(1),
          sequence = simulation.tick.value * 16L + sequence,
          space = SpaceId(0),
          payload = Payload.Core(action)
        )
      })
      .map(_.outcome)
      .toVector

  private def settings(partitions: Int): SimulationSettings =
    SimulationSettings(partitions = partitions, wheelSize = 8, initialCapacity = 4)

  private def create(module: Hawkers, seed: Long = 7L, partitions: Int = 1): Simulation =
    Simulation.create(
      module = module,
      seed = seed,
      spaces = Seq(SpaceId(0)),
      settings = settings(partitions),
      maps = SortedMap(SpaceId(0) -> module.layout.content)
    )

  private def entriesOf(simulation: Simulation): SortedMap[EntityId, SimulationState.MovementEntry] =
    SortedMap.from(
      simulation.snapshot().spaces.head.movement.getOrElse(fail("No movement state")).entries.map(entry => entry.entity -> entry)
    )
}

object SimulationRoamingSpec {
  val mapSize: MapSize = MapSize(width = 24, height = 12)

  val Street: MovementLayer =
    MovementLayer(name = "hawkers.street", kind = MovementLayer.Kind.Network, classes = Vector("road", "gatehouse", "garden"))
  val Strolling: CostProfile = CostProfile(
    name = "hawkers.strolling",
    layers = Vector(
      CostProfile.Layer(layer = Street.name, weights = Vector(CostProfile.Weight("road", 1), CostProfile.Weight("gatehouse", 2)))
    )
  )
  val Errand: RandomPurpose = RandomPurpose("hawkers.errand")

  val roaming: Roaming = Roaming(
    layer = Street.name,
    shortDistance = 9,
    longDistance = 9,
    longWalk = Roaming.LongWalk.Every(1),
    directions = Vector(Roaming.Direction.East, Roaming.Direction.West),
    junctionChoice = Roaming.JunctionChoice.UniformWithoutReverse,
    blockedBy = Vector("gatehouse"),
    extraWalkable = Vector("garden")
  )

  final case class Layout(
    roads: Vector[(Int, Int)],
    gatehouses: Vector[(Int, Int)] = Vector.empty,
    gardens: Vector[(Int, Int)] = Vector.empty,
    stalls: Vector[(Int, Int)] = Vector.empty
  ) {
    def content: MapContent = {
      def structures(entityType: String, tiles: Vector[(Int, Int)]): Vector[MapContent.Structure] =
        tiles.map { (x, y) =>
          MapContent.Structure(
            entityType = entityType,
            origin = TileCoordinate(x = x, y = y),
            orientation = Orientation.Rotated0,
            variant = 0,
            faction = FactionId.Empty
          )
        }
      MapContent
        .flat(mapSize)
        .copy(structures =
          structures(entityType = "hawkers.road", tiles = roads) ++
            structures(entityType = "hawkers.gatehouse", tiles = gatehouses) ++
            structures(entityType = "hawkers.garden", tiles = gardens) ++
            structures(entityType = "hawkers.stall", tiles = stalls)
        )
    }
  }

  enum Kind {
    case Hawker, Buyer
  }

  enum Plan {
    case Roam, RouteThenRoam, RoamThenRoute
  }

  final case class Spawn(kind: Kind, x: Int, y: Int, home: (Int, Int))

  abstract class Surface(typeName: String, movementClass: String)
      extends EntityType(
        name = typeName,
        phase = Phase.Terrain,
        placement = Some(
          Placement(
            variants = Vector(Placement.Variant(footprint = Footprint.rectangle(width = 1, height = 1))),
            surfaces = Vector(Placement.Surface(Street.name, movementClass))
          )
        )
      ) {
    override def update(context: EntityContext.Update): WakeRequest = WakeRequest.Never
  }

  abstract class Walker(typeName: String, speed: Int, stopped: Vector[MovementStatus])
      extends EntityType(
        name = typeName,
        phase = Phase.Walkers,
        movement = Some(Movement(profile = Strolling.name, speed = speed))
      ) {
    val home: Column.OfEntityId = entityColumn("home")
    val updates: Column.OfInt = intColumn("updates")
    val lastRun: Column.OfLong = longColumn("last-run")
    val lingering: Column.OfBoolean = booleanColumn("lingering")

    protected def act(context: EntityContext.Update, status: MovementStatus, house: EntityId): Unit

    final override def update(context: EntityContext.Update): WakeRequest = {
      context.set(updates, context.get(updates) + 1)
      context.set(lastRun, context.tick.value)
      val status = context.statusOf(context.self)
      if (stopped.contains(status)) {
        if (context.get(lingering)) context.despawn() else context.set(lingering, true)
        WakeRequest.at(Tick(context.tick.value + 3L))
      } else {
        act(context = context, status = status, house = context.get(home))
        WakeRequest.Never
      }
    }
  }

  final class Hawkers(
    val layout: Layout,
    spawns: Vector[Spawn],
    roaming: Roaming = SimulationRoamingSpec.roaming,
    speed: Int = 256,
    plan: Plan = Plan.Roam,
    again: Boolean = false,
    heights: Vector[(Long, (Int, Int), Int)] = Vector.empty,
    churn: Boolean = false
  ) extends GameModule {
    object RoadTile extends Surface(typeName = "hawkers.road", movementClass = "road")

    object Gatehouse extends Surface(typeName = "hawkers.gatehouse", movementClass = "gatehouse")

    object Garden extends Surface(typeName = "hawkers.garden", movementClass = "garden")

    object Stall
        extends EntityType(
          name = "hawkers.stall",
          phase = Phase.Buildings,
          placement = Some(
            Placement(
              variants = Vector(Placement.Variant(footprint = Footprint.rectangle(width = 1, height = 1))),
              attachment = Some(Placement.Attachment(layer = Street.name, distance = 1, metric = Distance.Manhattan))
            )
          )
        ) {
      override def update(context: EntityContext.Update): WakeRequest = WakeRequest.Never
    }

    object Hawker
        extends Walker(
          typeName = "hawkers.hawker",
          speed = speed,
          stopped =
            if (churn) Vector(MovementStatus.Failed, MovementStatus.GoalLost, MovementStatus.RoadLost) else Vector.empty
        ) {
      private val away: Goal = Goal.ToTile(layer = Street.name, tile = TileCoordinate(x = 8, y = 5))

      override protected def act(context: EntityContext.Update, status: MovementStatus, house: EntityId): Unit =
        if (status == MovementStatus.Idle || again && status == MovementStatus.Arrived) {
          if (!context.isAlive(house)) context.despawn()
          else
            plan match {
              case Plan.Roam          => context.roam(roaming = roaming, home = house, priority = 3)
              case Plan.RouteThenRoam =>
                context.route(goal = away, priority = 0, shared = false)
                context.roam(roaming = roaming, home = house, priority = 3)
              case Plan.RoamThenRoute =>
                context.roam(roaming = roaming, home = house, priority = 3)
                context.route(goal = away, priority = 0, shared = false)
            }
        }
    }

    object Buyer
        extends Walker(
          typeName = "hawkers.buyer",
          speed = speed,
          stopped =
            if (churn) Vector(MovementStatus.Arrived, MovementStatus.Failed, MovementStatus.GoalLost, MovementStatus.RoadLost)
            else Vector.empty
        ) {
      override protected def act(context: EntityContext.Update, status: MovementStatus, house: EntityId): Unit =
        if (status == MovementStatus.Idle) {
          if (context.isAlive(house)) context.route(goal = Goal.ToEntity(house), priority = 1, shared = false)
          else context.despawn()
        }
    }

    object Steward
        extends SimulationSystem[Vector[Int]](name = "hawkers.steward", stage = SystemStage.End, cadence = 1L, offset = 0L) {
      override def compute(context: SystemView.Compute): Vector[Int] = {
        val random = context.random(Errand)
        Vector.fill(3)(random.nextInt(1 << 16))
      }

      override def commit(context: SystemView.Commit, result: Vector[Int]): Unit = {
        heights.filter(_._1 == context.tick.value).foreach { (_, tile, height) =>
          context.setHeight(TileCoordinate(x = tile._1, y = tile._2), height)
        }
        if (churn && context.tick.value % 2L == 0L) {
          val stalls = Vector.newBuilder[EntityId]
          context.foreach(Stall)(stalls += _)
          val homes = stalls.result().sorted
          val leaving = homes.flatMap(stall => context.attachmentsOf(stall).map(stall -> _))
          if (leaving.nonEmpty && context.count(Hawker) + context.count(Buyer) < 12) {
            val (stall, tile) = leaving(result(0) % leaving.size)
            val walker = if (result(1) % 3 == 0) Buyer else Hawker
            val house = if (walker == Buyer) homes(result(2) % homes.size) else stall
            context.spawn(walker, WakeRequest.at(Tick(context.tick.value + 1L))) { spawned =>
              spawned.locate(layer = Street.name, tile = tile)
              spawned.set(walker.home, house)
            }: Unit
          }
        }
      }
    }

    override val id: ModuleId = ModuleId("hawkers")
    override val apiVersion: Int = EngineApi.Version
    override val schemaVersion: Int = 1
    override val behaviorVersion: Int = 1
    override val entityTypes: Seq[EntityType] = Seq(RoadTile, Gatehouse, Garden, Stall, Hawker, Buyer)
    override val tileLayers: Seq[TileLayer] = Seq.empty
    override val areaEffects: Seq[AreaEffect] = Seq.empty
    override val movementLayers: Seq[MovementLayer] = Seq(Street)
    override val costProfiles: Seq[CostProfile] = Seq(Strolling)
    override val transitions: Seq[Transition] = Seq.empty
    override val pathingSettings: PathingSettings = PathingSettings(budget = 1 << 20)
    override val placementConditions: Seq[PlacementCondition] = Seq.empty
    override val placementHandler: PlacementHandler = PlacementHandler.Free
    override val undoSettings: UndoSettings = UndoSettings.Disabled
    override val systems: Seq[SimulationSystem[?]] = Seq(Steward)
    override val eventHandlers: Seq[EventHandler] = Seq.empty
    override val actionHandlers: Seq[ActionHandler] = Seq.empty
    override val randomPurposes: Seq[RandomPurpose] = Seq(Errand)
    override val migrations: Seq[ModuleMigration] = Seq.empty

    override def initialize(context: SystemView.Setup): Unit =
      spawns.foreach { spawn =>
        val walker = if (spawn.kind == Kind.Hawker) Hawker else Buyer
        val found = Vector.newBuilder[EntityId]
        context.foreach(
          Stall,
          TileRectangle(origin = TileCoordinate(x = spawn.home._1, y = spawn.home._2), width = 1, height = 1)
        )(
          found += _
        )
        context.spawn(walker, WakeRequest.at(Tick(0L))) { spawned =>
          spawned.locate(layer = Street.name, tile = TileCoordinate(x = spawn.x, y = spawn.y))
          spawned.set(walker.home, found.result().head)
        }: Unit
      }
  }
}
