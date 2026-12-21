package io.github.sndnv.owe.runtime.session

import io.github.sndnv.owe.api.core.Fixed
import io.github.sndnv.owe.api.core.SpaceId
import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.entity.column.Column
import io.github.sndnv.owe.api.input.CoreAction
import io.github.sndnv.owe.api.input.InputAction
import io.github.sndnv.owe.api.input.InputResult
import io.github.sndnv.owe.api.input.Payload
import io.github.sndnv.owe.api.input.Routing
import io.github.sndnv.owe.api.map.Orientation
import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.api.map.TileRectangle
import io.github.sndnv.owe.game.testbed.TestbedActions
import io.github.sndnv.owe.game.testbed.TestbedModule
import io.github.sndnv.owe.protocol.input.CorePayload
import io.github.sndnv.owe.protocol.input.DemolishAction
import io.github.sndnv.owe.protocol.input.ModulePayload
import io.github.sndnv.owe.protocol.input.PlaceAction
import io.github.sndnv.owe.protocol.input.PlaceLineAction
import io.github.sndnv.owe.protocol.input.SlotRecord
import io.github.sndnv.owe.protocol.input.UndoAction
import io.github.sndnv.owe.protocol.save.ColumnKind
import io.github.sndnv.owe.protocol.session.Accepted
import io.github.sndnv.owe.protocol.session.Ack
import io.github.sndnv.owe.protocol.session.CandidateRecord
import io.github.sndnv.owe.protocol.session.CheckpointTaken
import io.github.sndnv.owe.protocol.session.ClientMessage
import io.github.sndnv.owe.protocol.session.Control
import io.github.sndnv.owe.protocol.session.ControlOutcome
import io.github.sndnv.owe.protocol.session.DemolishingResult
import io.github.sndnv.owe.protocol.session.DetailKind
import io.github.sndnv.owe.protocol.session.Input
import io.github.sndnv.owe.protocol.session.InputOutcome
import io.github.sndnv.owe.protocol.session.Inspect
import io.github.sndnv.owe.protocol.session.InspectedEntity
import io.github.sndnv.owe.protocol.session.LoopState
import io.github.sndnv.owe.protocol.session.Partial
import io.github.sndnv.owe.protocol.session.Pause
import io.github.sndnv.owe.protocol.session.Perf
import io.github.sndnv.owe.protocol.session.PlacingResult
import io.github.sndnv.owe.protocol.session.Probe
import io.github.sndnv.owe.protocol.session.ProbeOutcome
import io.github.sndnv.owe.protocol.session.Rectangle
import io.github.sndnv.owe.protocol.session.Rejected
import io.github.sndnv.owe.protocol.session.ReplayFrom
import io.github.sndnv.owe.protocol.session.Replayed
import io.github.sndnv.owe.protocol.session.RequestChecksums
import io.github.sndnv.owe.protocol.session.Resume
import io.github.sndnv.owe.protocol.session.ServerMessage
import io.github.sndnv.owe.protocol.session.SessionFailure
import io.github.sndnv.owe.protocol.session.SkippedTile
import io.github.sndnv.owe.protocol.session.Snapshot
import io.github.sndnv.owe.protocol.session.Speed
import io.github.sndnv.owe.protocol.session.StageTime
import io.github.sndnv.owe.protocol.session.Step
import io.github.sndnv.owe.protocol.session.TakeCheckpoint
import io.github.sndnv.owe.protocol.session.Text
import io.github.sndnv.owe.protocol.session.Tile
import io.github.sndnv.owe.protocol.session.Trace
import io.github.sndnv.owe.protocol.session.TraceEvents
import io.github.sndnv.owe.protocol.session.UndoingResult
import io.github.sndnv.owe.runtime.loop.Checkpoints
import io.github.sndnv.owe.runtime.loop.LoopListener
import io.github.sndnv.owe.runtime.observability.TickMetrics
import io.github.sndnv.owe.runtime.replay.BoroughModule
import io.github.sndnv.owe.runtime.replay.Goldens
import io.github.sndnv.owe.runtime.replay.ReplayRecords
import io.github.sndnv.owe.runtime.save.SaveScenarios
import io.github.sndnv.owe.runtime.verification.Checksums
import io.github.sndnv.owe.simulation.Simulation
import io.github.sndnv.owe.simulation.tick.TickObserver
import io.github.sndnv.owe.simulation.tick.TickStage
import io.github.sndnv.owe.simulation.tick.TraceEvent
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.immutable.SortedMap
import scala.collection.immutable.SortedSet
import scala.collection.mutable
import scala.concurrent.duration.*

class SessionRequestsSpec extends AnyFlatSpec with Matchers {
  import SessionHubSpec.Client
  import SessionHubSpec.Harness
  import SessionHubSpec.hello
  import SessionHubSpec.messages
  import SessionHubSpec.snapshots
  import SessionHubSpec.subscribe
  import SessionHubSpec.transit
  import SessionRequestsSpec.borough
  import SessionRequestsSpec.core
  import SessionRequestsSpec.entitiesOf
  import SessionRequestsSpec.input
  import SessionRequestsSpec.probe
  import SessionRequestsSpec.testbed

  "A SessionHub" should "apply inputs and answer every session with its own sequence numbers" in {
    val harness = Harness(initial = borough())
    val debug = harness.connect()
    val other = harness.connect(capabilities = Set(SessionHub.Capability.Observe, SessionHub.Capability.Input))
    val blind = harness.connect(capabilities = Set(SessionHub.Capability.Observe))
    def statue(x: Int, y: Int): CoreAction =
      CoreAction.Place(entityType = "borough.statue", origin = TileCoordinate(x = x, y = y), orientation = None)
    def occupant(x: Int, y: Int): EntityId =
      harness.initial.inspect(Goldens.boroughSpace)(_.occupant(TileCoordinate(x = x, y = y)))

    hello(debug)
    hello(other, language = "xx")
    hello(blind)
    harness.settle()
    Seq(debug, other, blind).foreach(messages)
    debug.send(input(sequence = 1L, action = statue(x = 2, y = 2)))
    other.send(input(sequence = 1L, action = statue(x = 2, y = 2)))
    debug.send(
      input(
        sequence = 2L,
        action = CoreAction.PlaceArea(
          entityType = "borough.statue",
          area = TileRectangle(origin = TileCoordinate(x = 1, y = 2), width = 3, height = 1)
        )
      )
    )
    other.send(input(sequence = 3L, action = statue(x = 5, y = 5)))
    harness.settle()
    val placed = Seq(debug, other).map(messages)
    harness.step(ticks = 1)
    val sequences = harness.initial.snapshot().spaces.head.undo.map(_.sequence)
    val first = occupant(x = 1, y = 2)
    debug.send(input(sequence = 3L, action = CoreAction.Undo(1L)))
    debug.send(
      ClientMessage.Message.Input(
        Input(sequence = 4L, payload = Input.Payload.Module(ModulePayload(kind = "borough.missing")))
      )
    )
    debug.send(
      input(
        sequence = 5L,
        action = CoreAction.Demolish(TileRectangle(origin = TileCoordinate(x = 1, y = 2), width = 1, height = 1))
      )
    )
    debug.send(input(sequence = 5L, action = statue(x = 9, y = 9)))
    other.send(input(sequence = 2L, action = CoreAction.Undo(1L)))
    blind.send(input(sequence = 1L, action = statue(x = 9, y = 9)))
    harness.settle()
    val undone = Seq(debug, other, blind).map(messages)
    debug.send(input(sequence = 0L, action = statue(x = 7, y = 7)))
    debug.send(input(sequence = 1L, action = statue(x = 8, y = 8)))
    harness.settle()

    def outcome(sequence: Long, outcome: InputOutcome.Outcome): ServerMessage.Message =
      ServerMessage.Message.InputOutcome(InputOutcome(sequence = sequence, outcome = outcome))
    def rejected(sequence: Long, text: String, key: String): ServerMessage.Message =
      outcome(sequence = sequence, outcome = InputOutcome.Outcome.Rejected(Rejected(reason = Some(Text(text = text, key = key)))))
    val accepted = InputOutcome.Outcome.Accepted(Accepted())

    placed shouldBe Seq(
      Vector(
        outcome(sequence = 1L, outcome = accepted),
        outcome(sequence = 2L, outcome = InputOutcome.Outcome.Partial(Partial(skipped = Seq(Tile(x = 2, y = 2)))))
      ),
      Vector(
        rejected(sequence = 1L, text = "Blocked: the tiles are not free", key = ""),
        outcome(sequence = 3L, outcome = accepted)
      )
    )
    sequences shouldBe Vector(1L, 2L, (1L << 32) | 3L)
    undone shouldBe Seq(
      Vector(
        rejected(sequence = 5L, text = "This input was already received", key = "owe.rejection.duplicate-input"),
        outcome(sequence = 3L, outcome = accepted),
        rejected(sequence = 4L, text = "Unknown action", key = "owe.rejection.unknown-action"),
        outcome(sequence = 5L, outcome = accepted)
      ),
      Vector(rejected(sequence = 2L, text = "Nothing to undo", key = "")),
      Vector(rejected(sequence = 1L, text = "This session is not allowed to do this", key = ""))
    )
    messages(debug) shouldBe Vector(outcome(sequence = 0L, outcome = accepted), outcome(sequence = 1L, outcome = accepted))
    Seq(occupant(x = 7, y = 7), occupant(x = 8, y = 8)).foreach(_ should not be EntityId.Empty)
    first should not be EntityId.Empty
    Seq(occupant(x = 1, y = 2), occupant(x = 2, y = 2)) shouldBe Seq(EntityId.Empty, EntityId.Empty)
    occupant(x = 3, y = 2) should not be EntityId.Empty
  }

  it should "reject inputs it cannot convert" in {
    val harness = Harness(initial = borough())
    val client = harness.connect()
    val statue = CoreAction.Place(entityType = "borough.statue", origin = TileCoordinate(x = 2, y = 2), orientation = None)
    def place(action: PlaceAction): CorePayload = CorePayload(CorePayload.Action.Place(action))
    val invalid = Seq(
      Input(sequence = -1L, payload = Input.Payload.Core(core(statue))),
      Input(sequence = 1L << 32, payload = Input.Payload.Core(core(statue))),
      Input(sequence = 10L),
      Input(sequence = 11L, payload = Input.Payload.Core(CorePayload())),
      Input(sequence = 12L, payload = Input.Payload.Core(place(PlaceAction(`type` = "borough.statue", orientation = Some(8))))),
      Input(
        sequence = 13L,
        payload = Input.Payload.Core(place(PlaceAction(`type` = "borough.statue", slot = Some(SlotRecord(parent = -5L)))))
      ),
      Input(
        sequence = 14L,
        payload = Input.Payload.Core(
          CorePayload(
            CorePayload.Action.PlaceLine(
              PlaceLineAction(`type` = "borough.road", fromX = 1, fromY = 1, toX = 3, toY = 1, routing = 3)
            )
          )
        )
      ),
      Input(
        sequence = 15L,
        payload = Input.Payload.Core(CorePayload(CorePayload.Action.Demolish(DemolishAction(width = 0, height = 1))))
      ),
      Input(sequence = 16L, payload = Input.Payload.Core(CorePayload(CorePayload.Action.Undo(UndoAction(sequence = -1L))))),
      Input(sequence = 17L, payload = Input.Payload.Core(CorePayload(CorePayload.Action.Undo(UndoAction(sequence = 1L << 32))))),
      Input(sequence = 18L, payload = Input.Payload.Module(ModulePayload(kind = "borough.missing", target = Some(-5L)))),
      Input(sequence = 19L, space = -1, payload = Input.Payload.Core(core(statue)))
    )
    val checksums = Checksums.of(harness.initial)

    hello(client)
    harness.settle()
    messages(client): Unit
    invalid.foreach(request => client.send(ClientMessage.Message.Input(request)))
    harness.settle()

    messages(client) shouldBe invalid.map { request =>
      ServerMessage.Message.InputOutcome(
        InputOutcome(
          sequence = request.sequence,
          outcome = InputOutcome.Outcome.Rejected(
            Rejected(reason = Some(Text(text = "The request is invalid", key = "owe.session.invalid-request")))
          )
        )
      )
    }
    Checksums.of(harness.initial) shouldBe checksums
  }

  it should "reject the inputs a replay discards" in {
    val harness = Harness(
      initial = transit(),
      checkpoints = Some(
        Checkpoints(format = Goldens.transit.format, module = () => Goldens.transit.module(), settings = Goldens.settings)
      )
    )
    val client = harness.connect(capabilities = Set(SessionHub.Capability.Input, SessionHub.Capability.Control))
    val demolish = CoreAction.Demolish(TileRectangle(origin = TileCoordinate(x = 6, y = 8), width = 1, height = 1))

    hello(client)
    client.send(ClientMessage.Message.Control(Control(Control.Command.Checkpoint(TakeCheckpoint()))))
    harness.settle()
    messages(client): Unit
    client.send(input(sequence = 1L, action = demolish))
    client.send(ClientMessage.Message.Control(Control(Control.Command.ReplayFrom(ReplayFrom(tick = 0L)))))
    client.send(input(sequence = 1L, action = demolish))
    harness.settle()

    messages(client) shouldBe Vector(
      ServerMessage.Message.InputOutcome(
        InputOutcome(
          sequence = 1L,
          outcome = InputOutcome.Outcome.Rejected(Rejected(reason = Some(Text(text = "The input was discarded by a replay"))))
        )
      ),
      ServerMessage.Message.ControlOutcome(ControlOutcome(ControlOutcome.Outcome.Replayed(Replayed(tick = 0L)))),
      ServerMessage.Message.InputOutcome(InputOutcome(sequence = 1L, outcome = InputOutcome.Outcome.Accepted(Accepted())))
    )
  }

  it should "answer probes with previews of what inputs would do" in {
    val harness = Harness(initial = borough())
    val client = harness.connect()
    val blind = harness.connect(capabilities = Set(SessionHub.Capability.Observe))
    def statue(x: Int, y: Int): CoreAction =
      CoreAction.Place(entityType = "borough.statue", origin = TileCoordinate(x = x, y = y), orientation = None)
    def occupant(x: Int, y: Int): EntityId =
      harness.initial.inspect(Goldens.boroughSpace)(_.occupant(TileCoordinate(x = x, y = y)))
    def ask(client: Client, request: ClientMessage.Message): ProbeOutcome.Outcome = {
      client.send(request)
      harness.settle()
      messages(client).collect { case ServerMessage.Message.ProbeOutcome(outcome) => outcome } match {
        case Vector(outcome) => outcome.outcome
        case other           => fail(s"Expected one probe outcome but received [$other]")
      }
    }
    def rejected(text: String, key: String): ProbeOutcome.Outcome =
      ProbeOutcome.Outcome.Rejected(Rejected(reason = Some(Text(text = text, key = key))))
    val workshop = CoreAction.Place(
      entityType = "borough.workshop",
      origin = TileCoordinate(x = 6, y = 6),
      orientation = Some(Orientation.Rotated90)
    )
    val invalid = "The request is invalid" -> "owe.session.invalid-request"

    Seq(client, blind).foreach(hello(_))
    client.send(input(sequence = 1L, action = statue(x = 2, y = 2)))
    client.send(input(sequence = 2L, action = statue(x = 4, y = 4)))
    client.send(
      input(
        sequence = 3L,
        action = CoreAction.Demolish(TileRectangle(origin = TileCoordinate(x = 4, y = 4), width = 1, height = 1))
      )
    )
    harness.step(ticks = 1)
    Seq(client, blind).foreach(messages)
    val statueId = occupant(x = 2, y = 2)
    val checksums = Checksums.of(harness.initial)

    val previews = Seq(
      ask(client, probe(sequence = 1L, action = workshop)),
      ask(
        client,
        probe(
          sequence = 2L,
          action = CoreAction.PlaceArea(
            entityType = "borough.statue",
            area = TileRectangle(origin = TileCoordinate(x = 1, y = 2), width = 3, height = 1)
          )
        )
      ),
      ask(
        client,
        probe(
          sequence = 3L,
          action = CoreAction.Demolish(TileRectangle(origin = TileCoordinate(x = 2, y = 2), width = 1, height = 1))
        )
      ),
      ask(client, probe(sequence = 4L, action = CoreAction.Undo(1L))),
      ask(client, probe(sequence = 5L, action = CoreAction.Undo(3L))),
      ask(client, probe(sequence = 6L, action = statue(x = 2, y = 2))),
      ask(client, probe(sequence = 7L, action = statue(x = 2, y = 2), space = 3)),
      ask(blind, probe(sequence = 8L, action = statue(x = 9, y = 9)))
    )
    val invalids = Seq(
      ClientMessage.Message.Probe(Probe(sequence = 9L)),
      ClientMessage.Message.Probe(Probe(sequence = 10L, action = Some(CorePayload()))),
      ClientMessage.Message.Probe(
        Probe(
          sequence = 11L,
          action = Some(CorePayload(CorePayload.Action.Place(PlaceAction(`type` = "borough.statue", orientation = Some(8)))))
        )
      ),
      probe(sequence = 12L, action = statue(x = 2, y = 2), space = -1),
      ClientMessage.Message.Probe(
        Probe(sequence = 13L, action = Some(CorePayload(CorePayload.Action.Undo(UndoAction(sequence = -1L)))))
      )
    ).map(ask(client, _))
    val unchanged = Checksums.of(harness.initial)
    Seq(100L, 101L, 102L).foreach(sequence => client.send(probe(sequence = sequence, action = statue(x = 9, y = 9))))
    harness.settle()
    val latest = messages(client)
    client.send(input(sequence = 4L, action = workshop))
    harness.settle()
    val built = occupant(x = 6, y = 6)

    previews shouldBe Seq(
      ProbeOutcome.Outcome.Placing(
        PlacingResult(
          placements = Seq(
            CandidateRecord(
              `type` = "borough.workshop",
              x = 6,
              y = 6,
              orientation = 1,
              footprint = Seq(Tile(x = 6, y = 6), Tile(x = 6, y = 7))
            )
          ),
          price = 30L
        )
      ),
      ProbeOutcome.Outcome.Placing(
        PlacingResult(
          placements = Seq(
            CandidateRecord(`type` = "borough.statue", x = 1, y = 2, footprint = Seq(Tile(x = 1, y = 2))),
            CandidateRecord(`type` = "borough.statue", x = 3, y = 2, footprint = Seq(Tile(x = 3, y = 2)))
          ),
          skipped = Seq(
            SkippedTile(
              tile = Some(Tile(x = 2, y = 2)),
              reason = Some(Text(text = "Blocked: the tiles are not free", key = "owe.rejection.placement-blocked"))
            )
          ),
          price = 10L
        )
      ),
      ProbeOutcome.Outcome.Demolishing(DemolishingResult(entities = Seq(statueId.value))),
      ProbeOutcome.Outcome.Undoing(UndoingResult(removing = Seq(statueId.value), price = 5L)),
      ProbeOutcome.Outcome.Undoing(
        UndoingResult(restoring =
          Seq(CandidateRecord(`type` = "borough.statue", x = 4, y = 4, footprint = Seq(Tile(x = 4, y = 4))))
        )
      ),
      rejected(text = "Blocked: the tiles are not free", key = "owe.rejection.placement-blocked"),
      rejected(text = "Unknown space", key = "owe.rejection.unknown-space"),
      rejected(text = "This session is not allowed to do this", key = "")
    )
    invalids shouldBe Seq.fill(5)(rejected(text = invalid._1, key = invalid._2))
    unchanged shouldBe checksums
    latest.map(_.probeOutcome.map(_.sequence)) shouldBe Vector(Some(102L))
    harness.initial.footprintOf(space = Goldens.boroughSpace, entity = built).map(tile => Tile(x = tile.x, y = tile.y)) shouldBe
      previews.head.placing.toSeq.flatMap(_.placements.head.footprint)
  }

  it should "leave the simulation unchanged when probing" in {
    val harness = Harness(initial = borough())
    val reference = borough()
    val client = harness.connect()
    val area = TileRectangle(origin = TileCoordinate(x = 0, y = 0), width = 6, height = 6)
    val probes = Seq(
      CoreAction.PlaceArea(entityType = "borough.house", area = area),
      CoreAction.PlaceLine(
        entityType = "borough.road",
        from = TileCoordinate(x = 0, y = 20),
        to = TileCoordinate(x = 12, y = 20),
        routing = Routing.Straight
      ),
      CoreAction.Demolish(TileRectangle(origin = TileCoordinate(x = 10, y = 10), width = 12, height = 12)),
      CoreAction.Undo(1L)
    )

    hello(client)
    (1 to 12).foreach { tick =>
      probes.zipWithIndex.foreach { (action, index) =>
        client.send(probe(sequence = tick * 10L + index, action = action))
        harness.settle()
      }
      harness.step(ticks = 1)
      reference.step()
      Checksums.of(harness.initial) shouldBe Checksums.of(reference)
    }
    messages(client).count(_.isProbeOutcome) shouldBe 48
  }

  it should "send the columns of inspected entities when they change, wherever the entities are" in {
    val harness = Harness(initial = testbed())
    val client = harness.connect()
    val blind = harness.connect(capabilities = Set(SessionHub.Capability.Observe))
    val here = entitiesOf(simulation = harness.initial, space = SpaceId(0))
    val there = entitiesOf(simulation = harness.initial, space = SpaceId(1))
    val missing = EntityId(index = 999, generation = 0)
    val farm = here.find(entity => harness.initial.inspect(SpaceId(0))(_.typeOf(entity).name) == "testbed.farm").get
    def current(): SortedMap[Long, InspectedEntity] =
      Replication.inspected(simulation = harness.initial, space = SpaceId(0), entities = here)
    def verify(record: InspectedEntity): Unit = {
      val entity = EntityId.fromValue(record.id)
      harness.initial.inspect(SpaceId(0)) { view =>
        val entityType = view.typeOf(entity)
        record.`type` shouldBe entityType.name
        record.fields.map(_.name) shouldBe entityType.columns.map(_.name)
        record.fields.zip(entityType.columns).foreach { (field, column) =>
          column match {
            case found: Column.OfInt =>
              val value = view.get(found, entity)
              (field.kind, field.raw, field.text) shouldBe (ColumnKind.COLUMN_KIND_INT, value.toLong, value.toString)
            case found: Column.OfFixed =>
              (field.kind, field.raw, Fixed.parse(field.text).raw.toLong) shouldBe
                (ColumnKind.COLUMN_KIND_FIXED, view.get(found, entity).raw.toLong, field.raw)
            case found: Column.OfLong =>
              val value = view.get(found, entity)
              (field.kind, field.raw, field.text) shouldBe (ColumnKind.COLUMN_KIND_LONG, value, value.toString)
            case found: Column.OfTick =>
              val value = view.get(found, entity).value
              (field.kind, field.raw, field.text) shouldBe (ColumnKind.COLUMN_KIND_TICK, value, value.toString)
            case found: Column.OfEntityId =>
              val value = view.get(found, entity).value
              (field.kind, field.raw, field.text) shouldBe (ColumnKind.COLUMN_KIND_ENTITY_ID, value, value.toString)
            case found: Column.OfBoolean =>
              val value = view.get(found, entity)
              (field.kind, field.raw, field.text) shouldBe (ColumnKind.COLUMN_KIND_BOOLEAN, if (value) 1L else 0L, value.toString)
          }
        }
      }
    }

    Seq(client, blind).foreach { session =>
      hello(session)
      subscribe(client = session, viewport = Rectangle(x = 0, y = 0, width = 8, height = 8))
    }
    harness.settle()
    Seq(client, blind).foreach(messages)
    client.send(ClientMessage.Message.Inspect(Inspect(entities = (here ++ there.take(1) :+ missing).map(_.value))))
    blind.send(ClientMessage.Message.Inspect(Inspect(entities = here.map(_.value))))
    harness.settle()
    val first = snapshots(client)
    val refused = messages(blind)
    first.last.inspected.foreach(verify)
    val held = mutable.TreeMap.from(first.last.inspected.map(record => record.id -> record))
    val seen = mutable.Set.from(held.values.flatMap(_.fields))
    def hold(snapshot: Snapshot): Unit = snapshot.inspected.foreach { record =>
      held.update(record.id, record)
      seen ++= record.fields
    }
    var partial = 0
    client.send(
      ClientMessage.Message.Input(
        Input(
          sequence = 1L,
          payload = Input.Payload.Module(
            ReplayRecords
              .toRecord(
                TestbedActions.boost(tick = Tick(0L), player = SessionHub.Player, sequence = 0L, space = SpaceId(0), farm = farm)
              )
              .getModule
          )
        )
      )
    )
    harness.settle()
    snapshots(client).foreach(hold)
    (1 to 12).foreach { _ =>
      val before = held.toMap
      harness.step(ticks = 1)
      val snapshot = snapshots(client).last
      val changed = current().values.filterNot(record => before.get(record.id).contains(record)).toVector
      snapshot.inspected shouldBe changed
      snapshot.inspected.foreach(verify)
      if (changed.nonEmpty && changed.size < here.size) partial += 1
      hold(snapshot)
    }
    client.send(ClientMessage.Message.Inspect(Inspect()))
    client.send(ClientMessage.Message.Inspect(Inspect(entities = Seq(-5L))))
    harness.settle()
    val cleared = messages(client)

    first.map(snapshot => (snapshot.inspected.map(_.id), snapshot.upserts, snapshot.removals)) shouldBe Vector(
      (here.map(_.value), Seq.empty, Seq.empty)
    )
    first.last.inspected.flatMap(_.fields.map(_.kind)).toSet shouldBe ColumnKind.values.filterNot(_.isColumnKindUnspecified).toSet
    seen.filter(_.kind == ColumnKind.COLUMN_KIND_FIXED).exists(_.text.contains(".")) shouldBe true
    seen.filter(_.kind == ColumnKind.COLUMN_KIND_BOOLEAN).map(field => (field.raw, field.text)) shouldBe
      Set((1L, "true"), (0L, "false"))
    partial should be > 0
    refused shouldBe Vector(
      ServerMessage.Message.Failure(
        SessionFailure(reason = Some(Text(text = "This session is not allowed to do this")), fatal = false)
      )
    )
    cleared.collect { case ServerMessage.Message.Snapshot(snapshot) => (snapshot.inspected, snapshot.removals) } shouldBe Vector(
      (Seq.empty, here.map(_.value))
    )
    cleared.collect { case ServerMessage.Message.Failure(failure) => failure.getReason.key } shouldBe Vector(
      "owe.session.invalid-request"
    )
  }

  it should "keep inspected entities in the interest of sessions outside their viewport" in {
    val harness = Harness(initial = transit())
    val tiles = harness.connect()
    val chunks = harness.connect()
    val space = Goldens.transitSpace
    val home = harness.initial.inspect(space) { view =>
      val found = mutable.ListBuffer.empty[EntityId]
      view.foreach(harness.initial.module.entityTypes.find(_.name == "testbed-transit.home").get)(found += _)
      found.find(entity => view.placementOf(entity).origin.x > 20).get
    }
    val origin = harness.initial.inspect(space)(_.placementOf(home).origin)

    hello(tiles)
    hello(chunks)
    subscribe(client = tiles, viewport = Rectangle(x = 0, y = 0, width = 4, height = 4))
    subscribe(
      client = chunks,
      viewport = Rectangle(x = 0, y = 0, width = 48, height = 32),
      detail = DetailKind.DETAIL_KIND_CHUNKS
    )
    harness.settle()
    val visible = snapshots(tiles).last.upserts.map(_.id)
    snapshots(chunks): Unit
    Seq(tiles, chunks).foreach(_.send(ClientMessage.Message.Inspect(Inspect(entities = Seq(home.value)))))
    harness.settle()
    val inspected = Seq(tiles, chunks).map(snapshots(_).last)
    tiles.send(input(sequence = 1L, action = CoreAction.Demolish(TileRectangle(origin = origin, width = 1, height = 1))))
    harness.settle()
    val demolished = Seq(tiles, chunks).map(snapshots(_).last)

    visible should not contain home.value
    inspected.map(snapshot => (snapshot.upserts.map(_.id), snapshot.inspected.map(_.id))) shouldBe Seq.fill(2)(
      (Seq(home.value), Seq(home.value))
    )
    inspected.last.summaries shouldBe empty
    inspected.head.upserts.head.getPlaced.footprint shouldBe Seq(Tile(x = origin.x, y = origin.y))
    demolished.map(snapshot => (snapshot.upserts, snapshot.inspected, snapshot.removals)) shouldBe Seq.fill(2)(
      (Seq.empty, Seq.empty, Seq(home.value))
    )
  }

  it should "tell sessions which entities in view are no longer inspected" in {
    val harness = Harness(initial = transit())
    val client = harness.connect()
    val space = Goldens.transitSpace
    val homes = harness.initial.inspect(space) { view =>
      val found = mutable.ListBuffer.empty[EntityId]
      view.foreach(harness.initial.module.entityTypes.find(_.name == "testbed-transit.home").get)(found += _)
      found.toVector
    }
    val near = homes.head
    val far = homes.last
    val origin = harness.initial.inspect(space)(_.placementOf(near).origin)

    hello(client)
    subscribe(client = client, viewport = Rectangle(x = origin.x, y = origin.y, width = 1, height = 1))
    harness.settle()
    snapshots(client): Unit
    client.send(ClientMessage.Message.Inspect(Inspect(entities = Seq(near.value, far.value))))
    harness.settle()
    val inspected = snapshots(client).last
    client.send(ClientMessage.Message.Inspect(Inspect()))
    harness.settle()
    val dropped = snapshots(client).last

    homes.size should be > 1
    (inspected.inspected.map(_.id).toSet, inspected.uninspected) shouldBe (Set(near.value, far.value), Seq.empty)
    (dropped.upserts, dropped.inspected, dropped.uninspected, dropped.removals) shouldBe
      (Seq.empty, Seq.empty, Seq(near.value), Seq(far.value))
  }

  it should "send each session the trace events of the entities it traces" in {
    val harness = Harness(initial = transit())
    val module = Goldens.transit.module()
    val reference = transit()
    val even = harness.connect(capabilities = Set(SessionHub.Capability.Debug))
    val odd = harness.connect(capabilities = Set(SessionHub.Capability.Debug))
    val quiet = harness.connect(capabilities = Set(SessionHub.Capability.Debug))
    val blind = harness.connect(capabilities = Set(SessionHub.Capability.Observe))
    val evens = (0 until 1000 by 2).map(index => EntityId(index = index, generation = 0))
    val odds = (1 until 1000 by 2).map(index => EntityId(index = index, generation = 0))
    val expected = mutable.ListBuffer.empty[(Long, TraceEvent)]
    val observer = new TickObserver {
      override def started(space: SpaceId, stage: TickStage): Unit = ()

      override def finished(space: SpaceId, stage: TickStage, count: Int): Unit = ()

      override def traced: SortedSet[EntityId] = (evens ++ odds).to(SortedSet)

      override def trace(tick: Tick, event: TraceEvent): Unit = expected += tick.value -> event
    }
    def events(client: Client): Vector[(Long, Long, String)] =
      messages(client).collect { case ServerMessage.Message.TraceEvents(found) => found }.flatMap { found =>
        found.events.map(event => (found.tick, event.entity, event.kind.name + event.reason.name + event.detail))
      }
    def expectedFor(entities: Seq[EntityId]): Vector[(Long, Long, String)] =
      expected.toVector.filter((_, event) => entities.contains(event.entity)).flatMap { (tick, event) =>
        Outcomes.trace(tick = Tick(tick), events = Vector(event)).events.map { record =>
          (tick, record.entity, record.kind.name + record.reason.name + record.detail)
        }
      }

    Seq(even, odd, quiet, blind).foreach(hello(_))
    even.send(ClientMessage.Message.Trace(Trace(entities = evens.map(_.value))))
    odd.send(ClientMessage.Message.Trace(Trace(entities = odds.map(_.value))))
    quiet.send(ClientMessage.Message.Trace(Trace(entities = Seq(-5L))))
    blind.send(ClientMessage.Message.Trace(Trace(entities = evens.map(_.value))))
    harness.settle()
    val watched = harness.hub.watched
    val failures = Seq(quiet, blind).map(messages(_).filter(_.isFailure))
    Seq(even, odd).foreach(messages)
    (0 until 40).foreach { tick =>
      Goldens.transitScript(module = module, tick = tick).foreach(harness.loop.submit)
      harness.step(ticks = 1)
      val inputs = Goldens.transitScript(module = module, tick = tick)
      if (inputs.nonEmpty) reference.submit(inputs, observer): Unit
      reference.step(observer)
    }
    val traced = Seq(even, odd).map(events)
    val silent = messages(quiet)
    even.connection.disconnect()
    harness.settle()

    watched shouldBe (evens ++ odds).to(SortedSet)
    failures shouldBe Seq(
      Vector(
        ServerMessage.Message.Failure(
          SessionFailure(reason = Some(Text(text = "The request is invalid", key = "owe.session.invalid-request")))
        )
      ),
      Vector(ServerMessage.Message.Failure(SessionFailure(reason = Some(Text(text = "This session is not allowed to do this")))))
    )
    Seq(quiet, blind).map(_.inbox.closed) shouldBe Seq(false, false)
    silent shouldBe empty
    traced shouldBe Seq(expectedFor(evens), expectedFor(odds))
    traced.take(2).foreach(_ should not be empty)
    harness.hub.watched shouldBe odds.to(SortedSet)
  }

  it should "hold back stage times and trace events while snapshots are held back" in {
    val harness = Harness(initial = transit(), window = 1)
    val client = harness.connect()
    def acknowledge(): Unit = {
      client.send(ClientMessage.Message.Ack(Ack(tick = harness.loop.tick.value)))
      harness.settle()
    }

    hello(client)
    subscribe(client = client, viewport = Rectangle(x = 0, y = 0, width = 8, height = 8))
    client.send(
      ClientMessage.Message.Trace(Trace(entities = (0 until 1000).map(index => EntityId(index = index, generation = 0).value)))
    )
    harness.settle()
    messages(client)
    harness.step(ticks = 1)
    val first = messages(client)
    harness.step(ticks = 3)
    val behind = messages(client)
    acknowledge()
    val caught = messages(client)
    acknowledge()
    harness.step(ticks = 1)
    val resumed = messages(client)

    first.filter(message => message.isSnapshot || message.isPerf) shouldBe empty
    first.filter(_.isTraceEvents) should not be empty
    behind shouldBe empty
    caught.map(_.isSnapshot) shouldBe Vector(true)
    resumed.filter(_.isTraceEvents) should not be empty
    resumed.collect { case ServerMessage.Message.Perf(perf) => (perf.tick, perf.ticks) } shouldBe Vector((4L, 5))
  }

  it should "reject the empty entity ID in inspect and trace requests" in {
    val harness = Harness(initial = transit())
    val client = harness.connect()

    hello(client)
    harness.settle()
    messages(client)
    client.send(ClientMessage.Message.Inspect(Inspect(entities = Seq(-1L))))
    client.send(ClientMessage.Message.Trace(Trace(entities = Seq(-1L))))
    harness.settle()

    messages(client) shouldBe Vector.fill(2)(
      ServerMessage.Message.Failure(
        SessionFailure(reason = Some(Text(text = "The request is invalid", key = "owe.session.invalid-request")))
      )
    )
    harness.hub.watched shouldBe empty
  }

  it should "map every trace event kind and wake reason" in {
    def snake(name: String): String = name.replaceAll("([a-z])([A-Z])", "$1_$2").toUpperCase
    val entity = EntityId(index = 1, generation = 0)
    val other = EntityId(index = 2, generation = 3)
    val events = TraceEvent.Kind.values.toVector.map(kind =>
      TraceEvent(entity = entity, kind = kind, other = other, detail = kind.toString)
    ) ++
      TraceEvent.Reason.values.toVector.map(reason =>
        TraceEvent(entity = entity, kind = TraceEvent.Kind.Wake, reason = Some(reason))
      )

    val records = Outcomes.trace(tick = Tick(9L), events = events)

    records.tick shouldBe 9L
    records.events.map(_.kind.name) shouldBe events.map(event => s"TRACE_KIND_${snake(event.kind.toString)}")
    records.events.map(_.reason.name) shouldBe events.map { event =>
      event.reason.fold("WAKE_REASON_KIND_UNSPECIFIED")(reason => s"WAKE_REASON_KIND_${snake(reason.toString)}")
    }
    records.events.map(record => (record.entity, record.other, record.detail)) shouldBe
      events.map(event => (event.entity.value, event.other.value, event.detail))
  }

  it should "control the loop for sessions allowed to" in {
    val harness = Harness(
      initial = transit(),
      checkpoints = Some(
        Checkpoints(format = Goldens.transit.format, module = () => Goldens.transit.module(), settings = Goldens.settings)
      )
    )
    val disabled = Harness(initial = transit())
    val operator = harness.connect(capabilities = Set(SessionHub.Capability.Observe, SessionHub.Capability.Control))
    val debugger = harness.connect(capabilities = Set(SessionHub.Capability.Debug))
    val other = disabled.connect()
    var expected = Option.empty[Checksums]
    def control(client: Client, command: Control.Command): Unit = client.send(ClientMessage.Message.Control(Control(command)))
    def outcomes(client: Client): Vector[ControlOutcome.Outcome] =
      messages(client).collect { case ServerMessage.Message.ControlOutcome(outcome) => outcome.outcome }
    def loops(): Vector[LoopState] = snapshots(operator).map(_.getLoop)
    def rejected(text: String, key: String = ""): ControlOutcome.Outcome =
      ControlOutcome.Outcome.Rejected(Rejected(reason = Some(Text(text = text, key = key))))

    Seq(operator, debugger).foreach(hello(_))
    hello(other)
    subscribe(client = operator, viewport = Rectangle(x = 0, y = 0, width = 8, height = 8))
    harness.settle()
    Seq(operator, debugger).foreach(messages)
    control(operator, Control.Command.Checkpoint(TakeCheckpoint()))
    control(operator, Control.Command.Step(Step(ticks = 3)))
    harness.settle()
    val taken = messages(operator)
    val stepped = (taken.collect { case ServerMessage.Message.Snapshot(snapshot) => snapshot.tick }.max, harness.loop.tick)
    control(operator, Control.Command.Speed(Speed(percent = 200)))
    control(operator, Control.Command.Resume(Resume()))
    harness.settle()
    val resumed = loops().last
    control(operator, Control.Command.Pause(Pause()))
    harness.settle()
    val paused = loops().last
    Seq(
      Control.Command.Step(Step(ticks = 0)),
      Control.Command.Speed(Speed(percent = 0)),
      Control.Command.ReplayFrom(ReplayFrom(tick = 99L)),
      Control.Command.ReplayFrom(ReplayFrom(tick = -1L)),
      Control.Command.ReplayFrom(ReplayFrom(tick = 2L)),
      Control.Command.Checksums(RequestChecksums()),
      Control.Command.Empty
    ).foreach(control(operator, _))
    harness.settle()
    val answered = outcomes(operator)
    control(debugger, Control.Command.Pause(Pause()))
    harness.loop.execute(access => expected = Some(Checksums.of(access.simulation)))
    control(debugger, Control.Command.Checksums(RequestChecksums()))
    control(other, Control.Command.Checkpoint(TakeCheckpoint()))
    other.send(
      input(
        sequence = 1L,
        action = CoreAction.Demolish(TileRectangle(origin = TileCoordinate(x = 6, y = 8), width = 1, height = 1))
      )
    )
    harness.settle()
    disabled.settle()
    control(other, Control.Command.Checksums(RequestChecksums()))
    disabled.settle()

    taken.collect { case ServerMessage.Message.ControlOutcome(outcome) => outcome.outcome } shouldBe Vector(
      ControlOutcome.Outcome.Checkpoint(CheckpointTaken(tick = 0L))
    )
    stepped shouldBe (3L, Tick(3L))
    resumed shouldBe LoopState(paused = false, speed = 200, checkpoints = Seq(0L))
    paused shouldBe LoopState(paused = true, speed = 200, checkpoints = Seq(0L))
    answered shouldBe Vector(
      rejected(text = "The number of ticks to step must be positive"),
      rejected(text = "This speed is not possible"),
      rejected(text = "This tick has not been reached yet"),
      rejected(text = "The request is invalid"),
      ControlOutcome.Outcome.Replayed(Replayed(tick = 2L)),
      rejected(text = "This session is not allowed to do this"),
      rejected(text = "The request is invalid")
    )
    harness.loop.tick shouldBe Tick(2L)
    outcomes(debugger) shouldBe Vector(
      rejected(text = "This session is not allowed to do this", key = "owe.session.capability-missing"),
      ControlOutcome.Outcome.Checksums(Outcomes.checksums(expected.get))
    )
    expected.get.tick shouldBe Tick(2L)
    expected.get.subsystems should not be empty
    outcomes(other) shouldBe Vector(
      rejected(text = "Checkpoints are disabled", key = "owe.loop.checkpoints-disabled"),
      rejected(
        text = "Inputs given while paused take effect with the next step; step once first",
        key = "owe.loop.inputs-outstanding"
      )
    )
  }

  it should "send the stage times since the last report to debug sessions" in {
    val metrics = mutable.ListBuffer.empty[TickMetrics]
    val recorder = new LoopListener {
      override def submitted(inputs: Seq[InputAction], results: Seq[InputResult]): Unit = ()

      override def stepped(simulation: Simulation): Unit = ()

      override def measured(measured: TickMetrics): Unit = metrics += measured
    }
    val harness = Harness(initial = transit(), listeners = Seq(recorder))
    val debugger = harness.connect(capabilities = Set(SessionHub.Capability.Observe, SessionHub.Capability.Debug))
    val observer = harness.connect(capabilities = Set(SessionHub.Capability.Observe))
    val idle = harness.connect(capabilities = Set(SessionHub.Capability.Debug))
    def perfs(client: Client): Vector[Perf] = messages(client).collect { case ServerMessage.Message.Perf(perf) => perf }

    Seq(debugger, observer, idle).foreach(hello(_))
    Seq(debugger, observer).foreach(subscribe(_, viewport = Rectangle(x = 0, y = 0, width = 8, height = 8)))
    harness.settle()
    Seq(debugger, observer, idle).foreach(messages)
    harness.advance = 1000L
    harness.step(ticks = 2)
    val paused = perfs(debugger)
    harness.loop.resume()
    harness.settle()
    (1 to 8).foreach { tick =>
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
    val running = perfs(debugger)
    val pending = mutable.Queue.from(metrics)

    paused.map(_.ticks) shouldBe Vector(1, 1)
    running.map(_.ticks) shouldBe Vector(2, 2, 2, 2)
    (paused ++ running).foreach { perf =>
      val slice = Vector.fill(perf.ticks)(pending.dequeue())
      perf shouldBe Perf(
        tick = slice.last.tick.value,
        ticks = slice.size,
        inputNanos = slice.map(_.inputsNanos).sum,
        stepNanos = slice.map(_.stepNanos).sum,
        stages = slice
          .flatMap(_.stages)
          .groupBy(stage => (stage.space.value, stage.stage.ordinal))
          .toVector
          .sortBy(_._1)
          .map { (_, stages) =>
            StageTime(
              space = stages.head.space.value,
              stage = stages.head.stage.toString,
              count = stages.map(_.count).sum,
              totalNanos = stages.map(_.nanos).sum,
              maxNanos = stages.map(_.nanos).max
            )
          }
      )
    }
    pending shouldBe empty
    running.exists(_.inputNanos > 0L) shouldBe true
    running.flatMap(_.stages).exists(stage => stage.maxNanos > 0L && stage.maxNanos < stage.totalNanos) shouldBe true
    perfs(observer) shouldBe empty
    perfs(idle) shouldBe empty
  }
}

object SessionRequestsSpec {
  def borough(): Simulation =
    Simulation.create(
      module = BoroughModule(),
      seed = 37L,
      spaces = Seq(Goldens.boroughSpace),
      settings = Goldens.settings,
      maps = SortedMap(Goldens.boroughSpace -> Goldens.boroughMap)
    )

  def testbed(): Simulation =
    Simulation.create(
      module = TestbedModule(clusters = 1),
      seed = 5L,
      spaces = Seq(SpaceId(0), SpaceId(1)),
      settings = SaveScenarios.settings
    )

  def core(action: CoreAction): CorePayload =
    ReplayRecords
      .toRecord(
        InputAction(
          tick = Tick(0L),
          player = SessionHub.Player,
          sequence = 0L,
          space = SpaceId(0),
          payload = Payload.Core(action)
        )
      )
      .getCore

  def input(sequence: Long, action: CoreAction): ClientMessage.Message =
    ClientMessage.Message.Input(Input(sequence = sequence, payload = Input.Payload.Core(core(action))))

  def probe(sequence: Long, action: CoreAction, space: Int = 0): ClientMessage.Message =
    ClientMessage.Message.Probe(Probe(sequence = sequence, space = space, action = Some(core(action))))

  def entitiesOf(simulation: Simulation, space: SpaceId): Vector[EntityId] =
    simulation.inspect(space) { view =>
      val found = mutable.ListBuffer.empty[EntityId]
      simulation.module.entityTypes.foreach(entityType => view.foreach(entityType)(found += _))
      found.toVector.sorted
    }
}
