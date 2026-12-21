package io.github.sndnv.owe.runtime.session

import io.github.sndnv.owe.api.core.SpaceId
import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.input.CoreAction
import io.github.sndnv.owe.api.input.InputAction
import io.github.sndnv.owe.api.input.Payload
import io.github.sndnv.owe.api.map.MapSize
import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.api.map.TileRectangle
import io.github.sndnv.owe.game.testbed.TestbedModule
import io.github.sndnv.owe.game.testbed.transit.TransitLayers
import io.github.sndnv.owe.protocol.save.ColumnKind
import io.github.sndnv.owe.protocol.save.ColumnSection
import io.github.sndnv.owe.protocol.session.Ack
import io.github.sndnv.owe.protocol.session.CapabilityKind
import io.github.sndnv.owe.protocol.session.ChunkRecord
import io.github.sndnv.owe.protocol.session.ChunkSummary
import io.github.sndnv.owe.protocol.session.ClientMessage
import io.github.sndnv.owe.protocol.session.DetailKind
import io.github.sndnv.owe.protocol.session.EntityRecord
import io.github.sndnv.owe.protocol.session.EntityTypeDescription
import io.github.sndnv.owe.protocol.session.Hello
import io.github.sndnv.owe.protocol.session.Inspect
import io.github.sndnv.owe.protocol.session.InspectedEntity
import io.github.sndnv.owe.protocol.session.LocationRecord
import io.github.sndnv.owe.protocol.session.LoopState
import io.github.sndnv.owe.protocol.session.PlacedRecord
import io.github.sndnv.owe.protocol.session.Rectangle
import io.github.sndnv.owe.protocol.session.ServerMessage
import io.github.sndnv.owe.protocol.session.SessionFailure
import io.github.sndnv.owe.protocol.session.Snapshot
import io.github.sndnv.owe.protocol.session.SpaceDescription
import io.github.sndnv.owe.protocol.session.Subscribe
import io.github.sndnv.owe.protocol.session.Text
import io.github.sndnv.owe.protocol.session.Tile
import io.github.sndnv.owe.protocol.session.TileLayerDescription
import io.github.sndnv.owe.protocol.session.Welcome
import io.github.sndnv.owe.runtime.loop.Checkpoints
import io.github.sndnv.owe.runtime.loop.LoopListener
import io.github.sndnv.owe.runtime.loop.TickLoop
import io.github.sndnv.owe.runtime.loop.TickLoopSpec
import io.github.sndnv.owe.runtime.replay.Goldens
import io.github.sndnv.owe.runtime.save.ColumnSections
import io.github.sndnv.owe.runtime.save.SaveScenarios
import io.github.sndnv.owe.runtime.text.TextFormatter
import io.github.sndnv.owe.simulation.Simulation
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.immutable.SortedMap
import scala.collection.mutable
import scala.concurrent.duration.*
import scala.util.Random

class SessionHubSpec extends AnyFlatSpec with Matchers {
  import SessionHubSpec.Client
  import SessionHubSpec.Harness
  import SessionHubSpec.Inbox
  import SessionHubSpec.Replica
  import SessionHubSpec.hello
  import SessionHubSpec.loopFailed
  import SessionHubSpec.messages
  import SessionHubSpec.snapshots
  import SessionHubSpec.subscribe
  import SessionHubSpec.transit

  "A SessionHub" should "greet sessions with the engine, the module, the spaces and the loop" in {
    val harness = Harness(initial = transit())
    val module = harness.initial.module
    val client = harness.connect(capabilities = Set(SessionHub.Capability.Debug, SessionHub.Capability.Observe))
    val everything = harness.connect()

    hello(client)
    hello(everything)
    harness.settle()

    messages(client) shouldBe Vector(
      ServerMessage.Message.Welcome(
        Welcome(
          engineSchema = 3,
          engineBehavior = Simulation.BehaviorVersion,
          module = "testbed-transit",
          moduleSchema = module.schemaVersion,
          moduleBehavior = module.behaviorVersion,
          player = 0,
          capabilities = Seq(CapabilityKind.CAPABILITY_KIND_OBSERVE, CapabilityKind.CAPABILITY_KIND_DEBUG),
          tickNanos = 50000000L,
          chunkSize = 16,
          spaces = Seq(SpaceDescription(id = 0, width = 48, height = 32)),
          entityTypes = module.entityTypes.map { entityType =>
            EntityTypeDescription(
              name = entityType.name,
              phase = entityType.phase.toString,
              placed = entityType.placement.isDefined,
              mobile = entityType.movement.isDefined
            )
          },
          tileLayers = Seq(
            TileLayerDescription(name = "testbed-transit.ground", kind = ColumnKind.COLUMN_KIND_INT),
            TileLayerDescription(name = "testbed-transit.depth", kind = ColumnKind.COLUMN_KIND_INT),
            TileLayerDescription(name = "testbed-transit.served", kind = ColumnKind.COLUMN_KIND_TICK)
          ),
          movementLayers = module.movementLayers.map(_.name),
          actionKinds = module.actionHandlers.map(_.kind.name),
          tick = 0L,
          loop = Some(LoopState(paused = true, speed = 100)),
          maxRate = 30
        )
      )
    )
    val welcome = welcomes(everything).head
    welcome.capabilities shouldBe CapabilityKind.values.filterNot(_.isCapabilityKindUnspecified)
    welcome.entityTypes should contain allOf (
      EntityTypeDescription(name = "testbed-transit.road", phase = "Terrain", placed = true, mobile = false),
      EntityTypeDescription(name = "testbed-transit.home", phase = "Buildings", placed = true, mobile = false),
      EntityTypeDescription(name = "testbed-transit.cart", phase = "Walkers", placed = false, mobile = true),
      EntityTypeDescription(name = "testbed-transit.ledger", phase = "Terrain", placed = false, mobile = false)
    )
    welcome.movementLayers should not be empty
    welcome.actionKinds shouldBe empty
  }

  it should "describe spaces without maps and every kind of tile layer" in {
    val testbed = Harness(
      initial = Simulation.create(
        module = TestbedModule(clusters = 1),
        seed = 5L,
        spaces = Seq(SpaceId(0), SpaceId(1)),
        settings = SaveScenarios.settings
      )
    )
    val plots = Harness(initial = SaveScenarios.plots())
    val unmapped = testbed.connect()
    val layered = plots.connect()

    hello(unmapped)
    hello(layered)
    testbed.settle()
    plots.settle()

    val first = welcomes(unmapped).head
    first.spaces shouldBe Seq(SpaceDescription(id = 0, width = 0, height = 0), SpaceDescription(id = 1, width = 0, height = 0))
    first.tileLayers shouldBe empty
    first.actionKinds should not be empty
    welcomes(layered).head.tileLayers.map(_.kind) shouldBe Seq(
      ColumnKind.COLUMN_KIND_INT,
      ColumnKind.COLUMN_KIND_FIXED,
      ColumnKind.COLUMN_KIND_LONG,
      ColumnKind.COLUMN_KIND_TICK,
      ColumnKind.COLUMN_KIND_ENTITY_ID,
      ColumnKind.COLUMN_KIND_BOOLEAN
    )

    val layers = plots.initial.module.tileLayers.map(_.name)
    subscribe(client = layered, viewport = Rectangle(x = 0, y = 0, width = 4, height = 4), overlays = layers)
    plots.settle()
    val indices = rowMajor(MapSize(width = 20, height = 18).chunkBounds(0)).map(tile => tile.y * 20 + tile.x)
    val expected = plots.initial.snapshot().spaces.head.map.toSeq.flatMap(_.layers).map(ColumnSections.toSection).map { section =>
      section.copy(
        ints = indices.flatMap(section.ints.lift),
        longs = indices.flatMap(section.longs.lift),
        booleans = indices.flatMap(section.booleans.lift)
      )
    }
    val chunk = snapshots(layered).last.chunks.head
    chunk.layers.map(_.name) shouldBe layers
    chunk.layers.sortBy(_.name) shouldBe expected.sortBy(_.name)
    expected.map(section => section.ints.size + section.longs.size + section.booleans.size) shouldBe Seq.fill(6)(256)
  }

  it should "require a hello first and reject empty requests" in {
    val harness = Harness(initial = transit())
    val early = harness.connect()
    val greeted = harness.connect(capabilities = Set(SessionHub.Capability.Observe))

    subscribe(client = early, viewport = Rectangle(x = 0, y = 0, width = 8, height = 8))
    hello(early)
    hello(greeted)
    greeted.send(ClientMessage.Message.Empty)
    harness.settle()

    messages(early) shouldBe Vector(
      ServerMessage.Message.Failure(
        SessionFailure(
          reason = Some(Text(text = "The session must start with a hello", key = "owe.session.hello-required")),
          fatal = true
        )
      )
    )
    early.inbox.closed shouldBe true
    messages(greeted).drop(1) shouldBe Vector(
      ServerMessage.Message.Failure(
        SessionFailure(reason = Some(Text(text = "The request is invalid", key = "")), fatal = false)
      )
    )
    greeted.inbox.closed shouldBe false
  }

  it should "reject subscriptions it cannot serve" in {
    val harness = Harness(initial = transit())
    val blind = harness.connect(capabilities = Set(SessionHub.Capability.Debug))
    val client = harness.connect()
    val limit = MapSize.MaxDimension
    val valid = Subscribe(
      space = 0,
      viewport = Some(Rectangle(x = 0, y = 0, width = 8, height = 8)),
      detail = DetailKind.DETAIL_KIND_TILES,
      rate = 10
    )
    def viewport(x: Int, y: Int, width: Int, height: Int): Subscribe =
      valid.withViewport(Rectangle(x = x, y = y, width = width, height = height))
    val rejected = Seq(
      valid.withSpace(1) -> "owe.session.unknown-space",
      valid.withSpace(-1) -> "owe.session.unknown-space",
      valid.clearViewport -> "owe.session.invalid-viewport",
      viewport(x = 0, y = 0, width = 0, height = 8) -> "owe.session.invalid-viewport",
      viewport(x = 0, y = 0, width = limit + 1, height = 8) -> "owe.session.invalid-viewport",
      viewport(x = 0, y = 0, width = 8, height = 0) -> "owe.session.invalid-viewport",
      viewport(x = 0, y = 0, width = 8, height = limit + 1) -> "owe.session.invalid-viewport",
      viewport(x = -limit - 1, y = 0, width = 8, height = 8) -> "owe.session.invalid-viewport",
      viewport(x = limit + 1, y = 0, width = 8, height = 8) -> "owe.session.invalid-viewport",
      viewport(x = 0, y = -limit - 1, width = 8, height = 8) -> "owe.session.invalid-viewport",
      viewport(x = 0, y = limit + 1, width = 8, height = 8) -> "owe.session.invalid-viewport",
      valid.withRate(0) -> "owe.session.invalid-rate",
      valid.withRate(31) -> "owe.session.invalid-rate",
      valid.withDetail(DetailKind.DETAIL_KIND_UNSPECIFIED) -> "owe.session.invalid-detail",
      valid.withDetail(DetailKind.Unrecognized(9)) -> "owe.session.invalid-detail",
      valid.withOverlays(Seq("testbed-transit.missing")) -> "owe.session.unknown-overlay",
      valid.withOverlays(Seq("testbed-transit.ground", "testbed-transit.ground")) -> "owe.session.unknown-overlay"
    )
    val accepted = Seq(
      viewport(x = -limit, y = -limit, width = limit, height = limit),
      viewport(x = limit, y = limit, width = 1, height = 1),
      viewport(x = 48, y = 0, width = 8, height = 8),
      viewport(x = 0, y = 32, width = 8, height = 8),
      valid.withRate(1),
      valid.withRate(30),
      valid.withDetail(DetailKind.DETAIL_KIND_CHUNKS),
      valid.withOverlays(Seq("testbed-transit.depth", "testbed-transit.ground"))
    )

    hello(blind)
    hello(client)
    blind.send(ClientMessage.Message.Subscribe(valid))
    (rejected.map(_._1) ++ accepted).foreach(subscribe => client.send(ClientMessage.Message.Subscribe(subscribe)))
    harness.settle()

    outcomes(blind) shouldBe Vector("welcome", "owe.session.capability-missing")
    outcomes(client) shouldBe Vector("welcome") ++ rejected.map(_._2) ++ accepted.map(_ => "snapshot")
  }

  it should "send exactly its interest when subscribed" in {
    val harness = Harness(initial = transit())
    val client = harness.connect(capabilities = Set(SessionHub.Capability.Observe))
    val debug = harness.connect(capabilities = Set(SessionHub.Capability.Observe, SessionHub.Capability.Debug))
    val viewport = Rectangle(x = 6, y = 4, width = 20, height = 14)
    val area = TileRectangle(origin = TileCoordinate(x = 6, y = 4), width = 20, height = 14)
    val simulation = harness.initial
    val space = Goldens.transitSpace
    val size = MapSize(width = 48, height = 32)

    hello(client)
    hello(debug)
    harness.step(ticks = 40)
    messages(client): Unit
    Seq(client, debug).foreach(session =>
      subscribe(client = session, viewport = viewport, overlays = Seq("testbed-transit.depth"))
    )
    harness.settle()

    val snapshot = snapshots(client).last
    val road = simulation.inspect(space)(_.occupant(TileCoordinate(x = 6, y = 8)))
    val walkers = snapshot.upserts.filter(_.body.isMobile)
    (snapshot.tick, snapshot.baseTick, snapshot.full, snapshot.space, snapshot.removals) shouldBe (40L, 0L, true, 0, Seq.empty)
    snapshot.loop shouldBe Some(LoopState(paused = true, speed = 100))
    snapshot.upserts.map(_.id).toSet shouldBe interest(simulation = simulation, area = area)
    snapshot.upserts.find(_.id == road.value) shouldBe Some(
      EntityRecord(
        id = road.value,
        `type` = "testbed-transit.road",
        body = EntityRecord.Body.Placed(
          PlacedRecord(
            x = 6,
            y = 8,
            orientation = 0,
            variant = simulation.inspect(space)(_.placementOf(road).variant),
            footprint = Seq(Tile(x = 6, y = 8)),
            parent = EntityId.Empty.value
          )
        )
      )
    )
    walkers should not be empty
    walkers.foreach { record =>
      val walker = EntityId.fromValue(record.id)
      val mobile = record.getMobile
      simulation.inspect(space) { view =>
        val location = view.locationOf(walker)
        (mobile.location, mobile.status, mobile.target, mobile.segment.map(segment => (segment.start, segment.end))) shouldBe (
          Some(LocationRecord(layer = location.layer, x = location.tile.x, y = location.tile.y)),
          view.statusOf(walker).toString,
          view.targetOf(walker).value,
          view.segmentOf(walker).map(segment => (segment.start.value, segment.end.value))
        )
        area.contains(location.tile) shouldBe true
      }
    }
    walkers.exists(_.getMobile.segment.isDefined) shouldBe true
    snapshot.chunks.map(chunk => (chunk.x, chunk.y)) shouldBe Seq((0, 0), (1, 0), (0, 1), (1, 1))
    snapshot.chunks.head shouldBe ChunkRecord(
      x = 0,
      y = 0,
      version = simulation.chunkVersion(space = space, chunk = 0),
      heights = rowMajor(size.chunkBounds(0)).map(tile => simulation.inspect(space)(_.height(tile))),
      layers = Seq(
        ColumnSection(
          name = "testbed-transit.depth",
          kind = ColumnKind.COLUMN_KIND_INT,
          ints = rowMajor(size.chunkBounds(0)).map(tile => simulation.inspect(space)(_.get(TransitLayers.depth, tile)))
        )
      )
    )
    snapshot.hud
      .take(3) shouldBe Seq(Text(text = "Tick 40", key = ""), Text(text = "Paused", key = ""), Text(text = "Space 0", key = ""))
    snapshot.hud.drop(3) shouldBe harness.initial.module.entityTypes
      .map(entityType => entityType.name -> simulation.inspect(space)(_.count(entityType)))
      .filter(_._2 > 0)
      .map((name, count) => Text(text = s"$name: $count", key = ""))
    snapshots(debug).last.hud.take(2).map(_.key) shouldBe Seq("owe.hud.tick", "owe.hud.paused")
  }

  it should "keep replicas built from deltas equal to full snapshots" in {
    val harness = Harness(initial = transit())
    val module = Goldens.transit.module()
    val random = Random(61L)
    val tiles = harness.connect()
    val chunks = harness.connect()
    val oracle = harness.connect()
    val tileReplica = Replica()
    val chunkReplica = Replica()
    val whole = Rectangle(x = 0, y = 0, width = 48, height = 32)
    val overlays = Seq("testbed-transit.ground")
    var viewport = Rectangle(x = 4, y = 2, width = 24, height = 20)
    var inspected = Seq.empty[Long]
    var sequence = 0L
    var removals = 0
    var moves = 0
    var fields = 0
    var dropped = 0
    var distant = 0

    def advance(ticks: Int): Unit =
      (0 until ticks).foreach { _ =>
        Goldens.transitScript(module = module, tick = harness.loop.tick.value.toInt).foreach(harness.loop.submit)
        harness.step(ticks = 1)
      }

    Seq(tiles, chunks, oracle).foreach(hello(_))
    subscribe(client = tiles, viewport = viewport, overlays = overlays)
    subscribe(client = chunks, viewport = whole, detail = DetailKind.DETAIL_KIND_CHUNKS)
    harness.settle()
    (0 until 80).foreach { _ =>
      random.nextInt(5) match {
        case 0 =>
          advance(ticks = 1 + random.nextInt(5))
        case 1 =>
          sequence += 1L
          harness.loop.submit(
            InputAction(
              tick = Tick(0L),
              player = SessionHub.Player,
              sequence = sequence,
              space = Goldens.transitSpace,
              payload = Payload.Core(
                CoreAction.Demolish(
                  TileRectangle(
                    origin = TileCoordinate(x = 2 + random.nextInt(40), y = 4 + random.nextInt(24)),
                    width = 2,
                    height = 2
                  )
                )
              )
            )
          )
          harness.settle()
          advance(ticks = 1)
        case 2 =>
          advance(ticks = 8)
        case 3 =>
          val candidates = harness.initial.inspect(Goldens.transitSpace) { view =>
            val found = mutable.ListBuffer.empty[Long]
            harness.initial.module.entityTypes.foreach(entityType => view.foreach(entityType)(found += _.value))
            found.toVector
          }
          inspected = Seq.fill(random.nextInt(5))(candidates(random.nextInt(candidates.size)))
          Seq(tiles, oracle).foreach(_.send(ClientMessage.Message.Inspect(Inspect(entities = inspected))))
          harness.settle()
        case _ =>
          viewport = Rectangle(
            x = random.nextInt(40) - 8,
            y = random.nextInt(28) - 8,
            width = 4 + random.nextInt(30),
            height = 4 + random.nextInt(20)
          )
          subscribe(client = tiles, viewport = viewport, overlays = overlays)
          harness.settle()
      }
      snapshots(tiles).foreach { snapshot =>
        removals += snapshot.removals.size
        moves += snapshot.upserts.count(record => record.body.isMobile && tileReplica.entities.contains(record.id))
        fields += snapshot.inspected.size
        dropped += snapshot.uninspected.size
        tileReplica.apply(snapshot)
        tiles.send(ClientMessage.Message.Ack(Ack(tick = snapshot.tick)))
      }
      snapshots(chunks).foreach { snapshot =>
        chunkReplica.apply(snapshot)
        chunks.send(ClientMessage.Message.Ack(Ack(tick = snapshot.tick)))
      }
      subscribe(client = oracle, viewport = viewport, overlays = overlays)
      harness.settle()
      val full = snapshots(oracle).last
      oracle.send(ClientMessage.Message.Ack(Ack(tick = full.tick)))
      subscribe(client = oracle, viewport = whole, detail = DetailKind.DETAIL_KIND_CHUNKS)
      harness.settle()
      val summaries = snapshots(oracle).last
      oracle.send(ClientMessage.Message.Ack(Ack(tick = summaries.tick)))

      val visible = Replication
        .clip(viewport = viewport, size = MapSize(width = 48, height = 32))
        .fold(Set.empty[Long])(area => interest(simulation = harness.initial, area = area))
      distant += full.upserts.count(record => !visible.contains(record.id))

      tileReplica.tick shouldBe harness.loop.tick.value
      tileReplica.entities.toMap shouldBe full.upserts.map(record => record.id -> record).toMap
      tileReplica.inspected.toMap shouldBe full.inspected.map(record => record.id -> record).toMap
      val alive = inspected.toSet.filter(id => harness.initial.spaceOf(EntityId.fromValue(id)).isDefined)
      full.inspected.map(_.id).toSet shouldBe alive
      full.upserts.map(_.id).toSet shouldBe visible ++ alive.filter { id =>
        harness.initial.inspect(Goldens.transitSpace) { view =>
          val entityType = view.typeOf(EntityId.fromValue(id))
          entityType.placement.isDefined || entityType.movement.isDefined
        }
      }
      full.chunks.foreach(chunk => tileReplica.chunks.get((chunk.x, chunk.y)) shouldBe Some(chunk))
      chunkReplica.summaries.toMap shouldBe summaries.summaries.map(summary => (summary.x, summary.y) -> summary).toMap
    }

    removals should be > 20
    moves should be > 20
    fields should be > 20
    dropped should be > 0
    distant should be > 5
    chunkReplica.summaries.values.map(_.walkers).sum should be > 0
  }

  it should "hold back snapshots while its window is full and catch up once acknowledged" in {
    val harness = Harness(initial = transit(), window = 2)
    val client = harness.connect()
    val eager = harness.connect()
    val whole = Rectangle(x = 0, y = 0, width = 48, height = 32)
    def acknowledge(tick: Long): Unit = {
      client.send(ClientMessage.Message.Ack(Ack(tick = tick)))
      harness.settle()
    }
    def sent(): Vector[(Long, Long, Boolean)] =
      snapshots(client).map(snapshot => (snapshot.tick, snapshot.baseTick, snapshot.full))

    Seq(client, eager).foreach { session =>
      hello(session)
      subscribe(client = session, viewport = whole)
    }
    harness.settle()
    eager.send(ClientMessage.Message.Ack(Ack(tick = 0L)))
    harness.settle()
    val early = snapshots(eager)
    (1 to 3).foreach(_ => harness.step(ticks = 1))
    val held = sent()
    acknowledge(tick = 0L)
    val caught = sent()
    harness.step(ticks = 1)
    val stalled = sent()
    acknowledge(tick = 3L)
    val resumed = sent()
    acknowledge(tick = 4L)
    val idle = sent()
    (1 to 3).foreach(_ => harness.step(ticks = 1))
    val filled = sent()
    subscribe(client = client, viewport = whole)
    harness.settle()
    val resubscribed = sent()
    acknowledge(tick = 6L)

    early.map(snapshot => (snapshot.tick, snapshot.full)) shouldBe Vector((0L, true))
    held shouldBe Vector((0L, 0L, true), (1L, 0L, false))
    caught shouldBe Vector((3L, 1L, false))
    stalled shouldBe empty
    resumed shouldBe Vector((4L, 3L, false))
    idle shouldBe empty
    filled shouldBe Vector((5L, 4L, false), (6L, 5L, false))
    resubscribed shouldBe empty
    sent() shouldBe Vector((7L, 0L, true))
  }

  it should "not let subscriptions bypass its window" in {
    val harness = Harness(initial = transit(), window = 2)
    val client = harness.connect()

    hello(client)
    (1 to 20).foreach { _ =>
      subscribe(client = client, viewport = Rectangle(x = 0, y = 0, width = 8, height = 8))
      harness.settle()
    }

    snapshots(client).map(snapshot => (snapshot.tick, snapshot.full)) shouldBe Vector((0L, true), (0L, true))
  }

  it should "send snapshots at the subscribed rate while running" in {
    val harness = Harness(initial = transit())
    val client = harness.connect()
    val fast = harness.connect()

    hello(client)
    hello(fast)
    subscribe(client = client, viewport = Rectangle(x = 0, y = 0, width = 8, height = 8), rate = 10)
    subscribe(client = fast, viewport = Rectangle(x = 0, y = 0, width = 8, height = 8), rate = 30)
    harness.settle()
    harness.loop.resume()
    harness.settle()
    (1 to 6).foreach { tick =>
      harness.loop.submit(
        InputAction(
          tick = Tick(0L),
          player = SessionHub.Player,
          sequence = tick.toLong,
          space = Goldens.transitSpace,
          payload =
            Payload.Core(CoreAction.Demolish(TileRectangle(origin = TileCoordinate(x = tick, y = 8), width = 1, height = 1)))
        )
      )
      harness.now += 50.millis.toNanos
      harness.loop.runOnce(): Unit
    }

    snapshots(client).map(snapshot => (snapshot.tick, snapshot.getLoop.paused, snapshot.hud(1).text)) shouldBe Vector(
      (0L, true, "Paused"),
      (0L, false, "Running at 100%"),
      (2L, false, "Running at 100%"),
      (4L, false, "Running at 100%"),
      (6L, false, "Running at 100%")
    )
    snapshots(fast).map(_.tick) shouldBe Vector(0L, 0L, 1L, 2L, 3L, 4L, 5L, 6L)
  }

  it should "send a snapshot after every step, input and change while paused" in {
    val harness = Harness(initial = transit())
    val client = harness.connect()
    def demolish(sequence: Long): InputAction =
      InputAction(
        tick = Tick(0L),
        player = SessionHub.Player,
        sequence = sequence,
        space = Goldens.transitSpace,
        payload = Payload.Core(CoreAction.Demolish(TileRectangle(origin = TileCoordinate(x = 6, y = 8), width = 1, height = 1)))
      )

    hello(client)
    subscribe(client = client, viewport = Rectangle(x = 0, y = 0, width = 16, height = 16))
    harness.settle()
    harness.step(ticks = 3)
    val stepped = snapshots(client)
    harness.loop.submit(demolish(sequence = 1L))
    harness.settle()
    val early = snapshots(client)
    harness.loop.submit(demolish(sequence = 2L))
    harness.step(ticks = 1)
    val combined = snapshots(client)
    harness.loop.speed(200)
    harness.settle()
    val faster = snapshots(client)
    harness.loop.resume()
    subscribe(client = client, viewport = Rectangle(x = 0, y = 0, width = 16, height = 16))
    harness.settle()

    stepped.map(_.tick) shouldBe Vector(0L, 1L, 2L, 3L)
    early.map(snapshot => (snapshot.tick, snapshot.removals.size)) shouldBe Vector((3L, 1))
    combined.map(_.tick) shouldBe Vector(4L)
    faster.map(snapshot => (snapshot.tick, snapshot.getLoop)) shouldBe Vector((4L, LoopState(paused = true, speed = 200)))
    snapshots(client).map(snapshot => (snapshot.full, snapshot.getLoop.paused)) shouldBe Vector((true, false))
  }

  it should "send full snapshots to every session after a replay" in {
    val harness = Harness(
      initial = transit(),
      checkpoints = Some(
        Checkpoints(format = Goldens.transit.format, module = () => Goldens.transit.module(), settings = Goldens.settings)
      )
    )
    val first = harness.connect()
    val second = harness.connect()

    Seq(first, second).foreach { client =>
      hello(client)
      subscribe(client = client, viewport = Rectangle(x = 0, y = 0, width = 48, height = 32))
    }
    harness.loop.execute(_.checkpoint(): Unit)
    harness.settle()
    harness.step(ticks = 5)
    Seq(first, second).foreach(messages)
    harness.loop.execute(_.replayFrom(Tick(2L)): Unit)
    harness.settle()

    Seq(first, second).map(snapshots(_).map(snapshot => (snapshot.tick, snapshot.baseTick, snapshot.full))) shouldBe Seq(
      Vector((2L, 0L, true)),
      Vector((2L, 0L, true))
    )
  }

  it should "fail every session when the loop fails" in {
    val harness = Harness(
      initial = Simulation.create(
        module = TickLoopSpec.Faulty(),
        seed = 1L,
        spaces = Seq(SaveScenarios.space),
        settings = SaveScenarios.settings
      )
    )
    val first = harness.connect()
    val second = harness.connect(link = Inbox(closing = () => throw IllegalStateException("close")))
    val third = harness.connect()

    Seq(first, second, third).foreach(hello(_))
    harness.settle()
    Seq(first, second, third).foreach(messages)
    val thread = harness.loop.start()
    harness.loop.step(1)
    thread.join(10000L)

    val failure = ServerMessage.Message.Failure(
      SessionFailure(
        reason = Some(Text(text = "The simulation stopped because of an error", key = "owe.session.loop-failed")),
        fatal = true
      )
    )
    Seq(first, second, third).map(messages) shouldBe Seq.fill(3)(Vector(failure))
    Seq(first, second, third).map(_.inbox.closed) shouldBe Seq(true, true, true)
  }

  it should "tell connections made after a loop failure that the loop failed" in {
    val harness = Harness(
      initial = Simulation.create(
        module = TickLoopSpec.Faulty(),
        seed = 1L,
        spaces = Seq(SaveScenarios.space),
        settings = SaveScenarios.settings
      )
    )
    val thread = harness.loop.start()
    harness.loop.step(1)
    thread.join(10000L)

    val observer = harness.connect(capabilities = Set(SessionHub.Capability.Observe))
    val debug = harness.connect()
    val broken = harness.connect(
      link = Inbox(sending = () => throw IllegalStateException("send"), closing = () => throw IllegalStateException("close"))
    )
    Seq(observer, debug, broken).foreach(hello(_))

    Seq(observer, debug, broken).map(messages) shouldBe Seq(
      Vector(loopFailed(key = "")),
      Vector(loopFailed(key = "owe.session.loop-failed")),
      Vector.empty
    )
    Seq(observer, debug, broken).map(_.inbox.closed) shouldBe Seq(true, true, true)
    broken.inbox.attempts shouldBe 1
    harness.loop.queued shouldBe 0
  }

  it should "tell connections whose registration was still queued when the loop failed" in {
    val harness = Harness(initial = transit())
    val registered = harness.connect()
    harness.settle()
    val waiting = harness.connect()
    hello(waiting)

    harness.hub.failed(IllegalStateException("failed"))
    harness.settle()

    Seq(registered, waiting).map(messages) shouldBe Seq(
      Vector(loopFailed(key = "owe.session.loop-failed")),
      Vector(loopFailed(key = "owe.session.loop-failed"))
    )
    Seq(registered, waiting).map(_.inbox.closed) shouldBe Seq(true, true)
  }

  it should "drop sessions whose links fail and forget disconnected sessions" in {
    val harness = Harness(initial = transit())
    val broken = harness.connect(link = Inbox(sending = () => throw IllegalStateException("send")))
    val leaving = harness.connect()
    val staying = harness.connect()

    hello(broken)
    harness.settle()
    hello(broken)
    Seq(leaving, staying).foreach { client =>
      hello(client)
      subscribe(client = client, viewport = Rectangle(x = 0, y = 0, width = 8, height = 8))
    }
    harness.settle()
    Seq(leaving, staying).foreach(messages)
    leaving.connection.disconnect()
    harness.step(ticks = 1)
    hello(leaving)
    harness.settle()

    broken.inbox.attempts shouldBe 1
    messages(leaving) shouldBe empty
    snapshots(staying).map(_.tick) shouldBe Vector(1L)
  }

  it should "reject invalid settings" in {
    an[IllegalArgumentException] should be thrownBy SessionHub.Settings(window = 0, maxRate = 1)
    an[IllegalArgumentException] should be thrownBy SessionHub.Settings(window = 1, maxRate = 0)
  }

  private def welcomes(client: Client): Vector[Welcome] = messages(client).collect {
    case ServerMessage.Message.Welcome(welcome) =>
      welcome
  }

  private def outcomes(client: Client): Vector[String] =
    messages(client).collect {
      case ServerMessage.Message.Welcome(_)                         => "welcome"
      case ServerMessage.Message.Snapshot(_)                        => "snapshot"
      case ServerMessage.Message.Failure(failure) if !failure.fatal => failure.getReason.key
    }

  private def rowMajor(bounds: TileRectangle): Seq[TileCoordinate] =
    for {
      y <- bounds.origin.y until bounds.origin.y + bounds.height
      x <- bounds.origin.x until bounds.origin.x + bounds.width
    } yield TileCoordinate(x = x, y = y)

  private def interest(simulation: Simulation, area: TileRectangle): Set[Long] =
    simulation.inspect(Goldens.transitSpace) { view =>
      simulation.module.entityTypes
        .flatMap { entityType =>
          val found = mutable.ListBuffer.empty[EntityId]
          view.foreach(entityType)(found += _)
          if (entityType.placement.isDefined)
            found.filter(entity => simulation.footprintOf(space = Goldens.transitSpace, entity = entity).exists(area.contains))
          else if (entityType.movement.isDefined) found.filter(entity => area.contains(view.locationOf(entity).tile))
          else Seq.empty
        }
        .map(_.value)
        .toSet
    }
}

object SessionHubSpec {
  final class Inbox(sending: () => Unit = () => (), closing: () => Unit = () => ()) extends Link {
    private val received = mutable.ListBuffer.empty[ServerMessage]
    var attempts: Int = 0
    var closed: Boolean = false

    override def send(message: ServerMessage): Unit = {
      attempts += 1
      sending()
      received += message
    }

    override def close(): Unit = {
      closed = true
      closing()
    }

    def drain(): Vector[ServerMessage.Message] = {
      val all = received.toVector.map(_.message)
      received.clear()
      all
    }
  }

  final class Client(val inbox: Inbox, val connection: SessionHub.Connection) {
    def send(message: ClientMessage.Message): Unit = connection.receive(ClientMessage(message = message))
  }

  final class Replica {
    val entities: mutable.TreeMap[Long, EntityRecord] = mutable.TreeMap.empty
    val chunks: mutable.TreeMap[(Int, Int), ChunkRecord] = mutable.TreeMap.empty
    val summaries: mutable.TreeMap[(Int, Int), ChunkSummary] = mutable.TreeMap.empty
    val inspected: mutable.TreeMap[Long, InspectedEntity] = mutable.TreeMap.empty
    var tick: Long = -1L

    def apply(snapshot: Snapshot): Unit = {
      if (snapshot.full) {
        entities.clear()
        chunks.clear()
        summaries.clear()
        inspected.clear()
      } else {
        require(snapshot.baseTick == tick, s"Snapshot based on [${snapshot.baseTick}] does not follow [$tick]")
        require(snapshot.upserts.forall(record => !entities.get(record.id).contains(record)), "Unchanged entities were resent")
        require(snapshot.inspected.forall(record => !inspected.get(record.id).contains(record)), "Unchanged fields were resent")
        require(
          snapshot.chunks.forall(chunk => !chunks.get((chunk.x, chunk.y)).exists(_.version == chunk.version)),
          "Unchanged chunks were resent"
        )
        require(
          snapshot.summaries.forall(summary => !summaries.get((summary.x, summary.y)).contains(summary)),
          "Unchanged summaries were resent"
        )
      }
      require(snapshot.uninspected.forall(inspected.contains), "Entities that were not inspected were uninspected")
      snapshot.removals.foreach { id =>
        entities.remove(id)
        inspected.remove(id)
      }
      snapshot.uninspected.foreach(inspected.remove)
      snapshot.upserts.foreach(record => entities.update(record.id, record))
      snapshot.inspected.foreach(record => inspected.update(record.id, record))
      snapshot.chunks.foreach(chunk => chunks.update((chunk.x, chunk.y), chunk))
      snapshot.summaries.foreach(summary => summaries.update((summary.x, summary.y), summary))
      tick = snapshot.tick
    }
  }

  final class Harness(
    val initial: Simulation,
    window: Int = 64,
    checkpoints: Option[Checkpoints] = None,
    listeners: Seq[LoopListener] = Seq.empty
  ) {
    var now: Long = 0L
    var advance: Long = 0L

    lazy val hub: SessionHub = SessionHub(
      execute = task => loop.execute(task),
      formatter = TextFormatter(module = initial.module.id, classLoader = classOf[SessionHubSpec].getClassLoader),
      settings = SessionHub.Settings(window = window, maxRate = 30),
      clock = () => clock()
    )

    lazy val loop: TickLoop = TickLoop(
      initial = initial,
      settings = TickLoop.Settings(tickDuration = 50.millis, latency = 0L, maxCatchUp = 100),
      clock = () => clock(),
      listeners = hub +: listeners,
      checkpoints = checkpoints
    )

    private def clock(): Long = {
      now += advance
      now
    }

    def connect(
      capabilities: Set[SessionHub.Capability] = SessionHub.Capability.values.toSet,
      link: Inbox = Inbox()
    ): Client =
      Client(inbox = link, connection = hub.connect(link = link, capabilities = capabilities))

    def settle(): Unit = (1 to 3).foreach(_ => loop.runOnce(): Unit)

    def step(ticks: Int): Unit = {
      loop.step(ticks)
      settle()
    }
  }

  def transit(): Simulation =
    Simulation.create(
      module = Goldens.transit.module(),
      seed = 41L,
      spaces = Seq(Goldens.transitSpace),
      settings = Goldens.settings,
      maps = SortedMap(Goldens.transitSpace -> Goldens.transitMap)
    )

  def hello(client: Client, language: String = "en"): Unit = client.send(ClientMessage.Message.Hello(Hello(language = language)))

  def subscribe(
    client: Client,
    viewport: Rectangle,
    overlays: Seq[String] = Seq.empty,
    detail: DetailKind = DetailKind.DETAIL_KIND_TILES,
    rate: Int = 10
  ): Unit =
    client.send(
      ClientMessage.Message.Subscribe(
        Subscribe(space = 0, viewport = Some(viewport), overlays = overlays, detail = detail, rate = rate)
      )
    )

  def messages(client: Client): Vector[ServerMessage.Message] = client.inbox.drain()

  def loopFailed(key: String): ServerMessage.Message =
    ServerMessage.Message.Failure(
      SessionFailure(reason = Some(Text(text = "The simulation stopped because of an error", key = key)), fatal = true)
    )

  def snapshots(client: Client): Vector[Snapshot] = messages(client).collect { case ServerMessage.Message.Snapshot(snapshot) =>
    snapshot
  }
}
