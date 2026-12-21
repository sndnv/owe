package io.github.sndnv.owe.protocol.session

import com.fasterxml.jackson.databind.JsonNode
import com.fasterxml.jackson.databind.ObjectMapper
import com.google.protobuf.ByteString
import io.github.sndnv.owe.protocol.input.CorePayload
import io.github.sndnv.owe.protocol.input.DemolishAction
import io.github.sndnv.owe.protocol.input.ModulePayload
import io.github.sndnv.owe.protocol.input.PlaceAction
import io.github.sndnv.owe.protocol.input.PlaceAreaAction
import io.github.sndnv.owe.protocol.input.PlaceLineAction
import io.github.sndnv.owe.protocol.input.SlotRecord
import io.github.sndnv.owe.protocol.input.UndoAction
import io.github.sndnv.owe.protocol.save.ColumnKind
import io.github.sndnv.owe.protocol.save.ColumnSection
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.immutable.SortedMap
import scala.jdk.CollectionConverters.*
import scala.util.Success

class SessionContractSpec extends AnyFlatSpec with Matchers {
  import SessionCodecSpec.cases
  import SessionContractSpec.client
  import SessionContractSpec.contract
  import SessionContractSpec.mapper
  import SessionContractSpec.server

  "The session contract" should "hold every server message exactly as the codec prints it" in {
    val messages = SessionContractSpec.entries(contract.get("server"))

    messages.keySet shouldBe server.keySet
    server.foreach { case (name, message) =>
      withClue(name)(mapper.readTree(SessionCodec.toJson(message)) shouldBe messages(name))
    }
  }

  it should "hold client messages that the codec reads as the expected messages" in {
    val messages = SessionContractSpec.entries(contract.get("client"))

    messages.keySet shouldBe client.keySet
    client.foreach { case (name, message) =>
      withClue(name)(SessionCodec.clientFromJson(mapper.writeValueAsString(messages(name))) shouldBe Success(message))
    }
  }

  it should "cover every case of every message the debug client sends or reads" in {
    client.values.map(_.message.number).toSeq.distinct.sorted shouldBe cases(ClientMessage.scalaDescriptor)
    client.values.flatMap(_.message.input).map(_.payload.number).toSeq.distinct.sorted shouldBe cases(Input.scalaDescriptor)
    client.values.flatMap(_.message.input).flatMap(_.payload.core).map(_.action.number).toSeq.distinct.sorted shouldBe
      cases(CorePayload.scalaDescriptor)
    client.values.flatMap(_.message.control).map(_.command.number).toSeq.distinct.sorted shouldBe cases(Control.scalaDescriptor)
    server.values.map(_.message.number).toSeq.distinct.sorted shouldBe cases(ServerMessage.scalaDescriptor)
    server.values.flatMap(_.message.snapshot).flatMap(_.upserts).map(_.body.number).toSeq.distinct.sorted shouldBe
      cases(EntityRecord.scalaDescriptor)
    server.values.flatMap(_.message.inputOutcome).map(_.outcome.number).toSeq.distinct.sorted shouldBe
      cases(InputOutcome.scalaDescriptor)
    server.values.flatMap(_.message.probeOutcome).map(_.outcome.number).toSeq.distinct.sorted shouldBe
      cases(ProbeOutcome.scalaDescriptor)
    server.values.flatMap(_.message.controlOutcome).map(_.outcome.number).toSeq.distinct.sorted shouldBe
      cases(ControlOutcome.scalaDescriptor)
  }
}

object SessionContractSpec {
  val mapper: ObjectMapper = new ObjectMapper()

  lazy val contract: JsonNode = {
    val stream = classOf[SessionContractSpec].getClassLoader.getResourceAsStream("owe/contract/session-messages.json")
    try mapper.readTree(stream)
    finally stream.close()
  }

  def entries(node: JsonNode): SortedMap[String, JsonNode] =
    SortedMap.from(node.properties().asScala.map(entry => entry.getKey -> entry.getValue))

  private val house: Long = 4294967297L

  private val walker: Long = 8589934594L

  private val idle: Long = 12884901891L

  private val none: Long = -1L

  private val road: String = "transit.road"

  private val loop: LoopState = LoopState(paused = true, speed = 100, checkpoints = Seq(0L, 10L))

  private val running: LoopState = LoopState(paused = false, speed = 200, checkpoints = Seq(0L, 10L))

  private val footprint: Seq[Tile] = Seq(Tile(x = 2, y = 3), Tile(x = 3, y = 3), Tile(x = 2, y = 4), Tile(x = 3, y = 4))

  private val owners: Seq[Long] = Seq(none, none, house, house, none, none, none, none)

  private def location(x: Int, y: Int, layer: String = road): LocationRecord = LocationRecord(layer = layer, x = x, y = y)

  private def chunk(version: Long, desirability: Seq[Int], flooded: Seq[Boolean]): ChunkRecord =
    ChunkRecord(
      x = 1,
      y = 1,
      version = version,
      heights = Seq(0, 1, 1, 2, 0, 0, 1, 3),
      layers = Seq(
        ColumnSection(name = "transit.desirability", kind = ColumnKind.COLUMN_KIND_INT, ints = desirability),
        ColumnSection(name = "transit.flooded", kind = ColumnKind.COLUMN_KIND_BOOLEAN, booleans = flooded),
        ColumnSection(name = "transit.owner", kind = ColumnKind.COLUMN_KIND_ENTITY_ID, longs = owners)
      )
    )

  private def inspected(occupants: Int, open: Boolean, visits: Long): InspectedEntity =
    InspectedEntity(
      id = house,
      `type` = "transit.house",
      fields = Seq(
        FieldRecord(name = "occupants", kind = ColumnKind.COLUMN_KIND_INT, raw = occupants.toLong, text = occupants.toString),
        FieldRecord(name = "upkeep", kind = ColumnKind.COLUMN_KIND_FIXED, raw = 98304L, text = "1.5"),
        FieldRecord(name = "founded", kind = ColumnKind.COLUMN_KIND_TICK, raw = 4L, text = "4"),
        FieldRecord(name = "owner", kind = ColumnKind.COLUMN_KIND_ENTITY_ID, raw = 0L, text = "0"),
        FieldRecord(name = "open", kind = ColumnKind.COLUMN_KIND_BOOLEAN, raw = if (open) 1L else 0L, text = open.toString),
        FieldRecord(name = "visits", kind = ColumnKind.COLUMN_KIND_LONG, raw = visits, text = visits.toString)
      )
    )

  private def serverMessage(message: ServerMessage.Message): ServerMessage = ServerMessage(message = message)

  private def clientMessage(message: ClientMessage.Message): ClientMessage = ClientMessage(message = message)

  private def input(sequence: Long, action: CorePayload.Action): ClientMessage =
    clientMessage(
      ClientMessage.Message.Input(Input(sequence = sequence, space = 0, payload = Input.Payload.Core(CorePayload(action))))
    )

  private def control(command: Control.Command): ClientMessage =
    clientMessage(ClientMessage.Message.Control(Control(command = command)))

  private val noMap: Text = Text(text = "This space has no map", key = "owe.rejection.no-map")

  private val place: PlaceAction = PlaceAction(`type` = "transit.house", x = 2, y = 3, orientation = Some(1))

  val server: SortedMap[String, ServerMessage] = SortedMap(
    "welcome" -> serverMessage(
      ServerMessage.Message.Welcome(
        Welcome(
          engineSchema = 3,
          engineBehavior = 2,
          module = "testbed-transit",
          moduleSchema = 1,
          moduleBehavior = 1,
          player = 0,
          capabilities = Seq(
            CapabilityKind.CAPABILITY_KIND_OBSERVE,
            CapabilityKind.CAPABILITY_KIND_INPUT,
            CapabilityKind.CAPABILITY_KIND_CONTROL,
            CapabilityKind.CAPABILITY_KIND_DEBUG
          ),
          tickNanos = 100000000L,
          chunkSize = 16,
          spaces = Seq(SpaceDescription(id = 0, width = 20, height = 18), SpaceDescription(id = 1, width = 0, height = 0)),
          entityTypes = Seq(
            EntityTypeDescription(name = "transit.house", phase = "build", placed = true, mobile = false),
            EntityTypeDescription(name = "transit.walker", phase = "move", placed = false, mobile = true),
            EntityTypeDescription(name = "transit.ledger", phase = "economy", placed = false, mobile = false)
          ),
          tileLayers = Seq(
            TileLayerDescription(name = "transit.desirability", kind = ColumnKind.COLUMN_KIND_INT),
            TileLayerDescription(name = "transit.flooded", kind = ColumnKind.COLUMN_KIND_BOOLEAN),
            TileLayerDescription(name = "transit.owner", kind = ColumnKind.COLUMN_KIND_ENTITY_ID)
          ),
          movementLayers = Seq(road, "transit.wall"),
          actionKinds = Seq("transit.boost"),
          tick = 12L,
          loop = Some(loop),
          maxRate = 30
        )
      )
    ),
    "snapshotFull" -> serverMessage(
      ServerMessage.Message.Snapshot(
        Snapshot(
          tick = 12L,
          baseTick = 0L,
          space = 0,
          loop = Some(loop),
          upserts = Seq(
            EntityRecord(
              id = house,
              `type` = "transit.house",
              body = EntityRecord.Body.Placed(
                PlacedRecord(x = 2, y = 3, orientation = 1, variant = 0, footprint = footprint, parent = none, faction = 1)
              )
            ),
            EntityRecord(
              id = walker,
              `type` = "transit.walker",
              body = EntityRecord.Body.Mobile(
                MobileRecord(
                  location = Some(location(x = 5, y = 6)),
                  status = "Moving",
                  segment = Some(
                    SegmentRecord(from = Some(location(x = 5, y = 6)), to = Some(location(x = 6, y = 6)), start = 12L, end = 16L)
                  ),
                  target = house
                )
              )
            ),
            EntityRecord(
              id = idle,
              `type` = "transit.walker",
              body =
                EntityRecord.Body.Mobile(MobileRecord(location = Some(location(x = 17, y = 16)), status = "Idle", target = none))
            )
          ),
          chunks = Seq(
            chunk(
              version = 7L,
              desirability = Seq(5, 4, 3, 2, 1, 0, -1, -2),
              flooded = Seq(false, false, true, true, false, false, false, true)
            )
          ),
          inspected = Seq(
            inspected(occupants = 3, open = true, visits = 123456789012L),
            InspectedEntity(
              id = walker,
              `type` = "transit.walker",
              fields = Seq(FieldRecord(name = "carrying", kind = ColumnKind.COLUMN_KIND_INT, raw = 2L, text = "2"))
            )
          ),
          hud = Seq(Text(text = "Tick 12", key = "owe.hud.tick"), Text(text = "Paused", key = "owe.hud.paused")),
          full = true
        )
      )
    ),
    "snapshotDelta" -> serverMessage(
      ServerMessage.Message.Snapshot(
        Snapshot(
          tick = 13L,
          baseTick = 12L,
          space = 0,
          loop = Some(running),
          upserts = Seq(
            EntityRecord(
              id = walker,
              `type` = "transit.walker",
              body = EntityRecord.Body.Mobile(
                MobileRecord(
                  location = Some(location(x = 6, y = 6)),
                  status = "Moving",
                  segment = Some(
                    SegmentRecord(
                      from = Some(location(x = 6, y = 6)),
                      to = Some(location(x = 7, y = 6, layer = "transit.wall")),
                      start = 16L,
                      end = 20L
                    )
                  ),
                  target = house
                )
              )
            )
          ),
          removals = Seq(idle),
          chunks = Seq(
            chunk(
              version = 8L,
              desirability = Seq(6, 4, 3, 2, 1, 0, -1, -2),
              flooded = Seq(false, false, true, true, false, false, false, false)
            )
          ),
          inspected = Seq(inspected(occupants = 4, open = false, visits = 123456789013L)),
          hud = Seq(Text(text = "Tick 13", key = "owe.hud.tick"), Text(text = "Running at 200%", key = "owe.hud.running")),
          full = false,
          uninspected = Seq(walker)
        )
      )
    ),
    "snapshotSummaries" -> serverMessage(
      ServerMessage.Message.Snapshot(
        Snapshot(
          tick = 14L,
          baseTick = 0L,
          space = 0,
          loop = Some(running),
          summaries =
            Seq(ChunkSummary(x = 0, y = 0, placed = 3, walkers = 2), ChunkSummary(x = 1, y = 1, placed = 0, walkers = 1)),
          full = true
        )
      )
    ),
    "inputAccepted" -> serverMessage(
      ServerMessage.Message.InputOutcome(InputOutcome(sequence = 1L, outcome = InputOutcome.Outcome.Accepted(Accepted())))
    ),
    "inputPartial" -> serverMessage(
      ServerMessage.Message.InputOutcome(
        InputOutcome(sequence = 2L, outcome = InputOutcome.Outcome.Partial(Partial(skipped = Seq(Tile(x = 4, y = 4)))))
      )
    ),
    "inputRejected" -> serverMessage(
      ServerMessage.Message.InputOutcome(
        InputOutcome(sequence = 3L, outcome = InputOutcome.Outcome.Rejected(Rejected(reason = Some(noMap))))
      )
    ),
    "probePlacing" -> serverMessage(
      ServerMessage.Message.ProbeOutcome(
        ProbeOutcome(
          sequence = 1L,
          outcome = ProbeOutcome.Outcome.Placing(
            PlacingResult(
              placements = Seq(
                CandidateRecord(`type` = "transit.house", x = 2, y = 3, orientation = 1, variant = 0, footprint = footprint)
              ),
              skipped = Seq(
                SkippedTile(
                  tile = Some(Tile(x = 9, y = 9)),
                  reason = Some(Text(text = "The tile is blocked by water", key = "owe.rejection.placement-blocked"))
                )
              ),
              price = 25L
            )
          )
        )
      )
    ),
    "probeDemolishing" -> serverMessage(
      ServerMessage.Message.ProbeOutcome(
        ProbeOutcome(
          sequence = 2L,
          outcome = ProbeOutcome.Outcome.Demolishing(DemolishingResult(entities = Seq(house), price = 5L))
        )
      )
    ),
    "probeUndoing" -> serverMessage(
      ServerMessage.Message.ProbeOutcome(
        ProbeOutcome(
          sequence = 3L,
          outcome = ProbeOutcome.Outcome.Undoing(UndoingResult(removing = Seq(house), price = 0L))
        )
      )
    ),
    "probeRejected" -> serverMessage(
      ServerMessage.Message.ProbeOutcome(
        ProbeOutcome(sequence = 4L, outcome = ProbeOutcome.Outcome.Rejected(Rejected(reason = Some(noMap))))
      )
    ),
    "traceEvents" -> serverMessage(
      ServerMessage.Message.TraceEvents(
        TraceEvents(
          tick = 13L,
          events = Seq(
            TraceEvent(
              entity = walker,
              kind = TraceKind.TRACE_KIND_WAKE,
              other = none,
              reason = WakeReasonKind.WAKE_REASON_KIND_ARRIVED
            ),
            TraceEvent(entity = walker, kind = TraceKind.TRACE_KIND_MESSAGE_IN, other = house, detail = "Delivery(3)")
          )
        )
      )
    ),
    "perf" -> serverMessage(
      ServerMessage.Message.Perf(
        Perf(
          tick = 13L,
          ticks = 2,
          inputNanos = 1500L,
          stepNanos = 250000L,
          stages = Seq(
            StageTime(space = 0, stage = "systems", count = 2, totalNanos = 200000L, maxNanos = 120000L),
            StageTime(space = 0, stage = "movement", count = 2, totalNanos = 40000L, maxNanos = 30000L)
          )
        )
      )
    ),
    "controlCheckpoint" -> serverMessage(
      ServerMessage.Message.ControlOutcome(
        ControlOutcome(outcome = ControlOutcome.Outcome.Checkpoint(CheckpointTaken(tick = 13L)))
      )
    ),
    "controlReplayed" -> serverMessage(
      ServerMessage.Message.ControlOutcome(ControlOutcome(outcome = ControlOutcome.Outcome.Replayed(Replayed(tick = 10L))))
    ),
    "controlChecksums" -> serverMessage(
      ServerMessage.Message.ControlOutcome(
        ControlOutcome(outcome =
          ControlOutcome.Outcome.Checksums(
            ChecksumsReport(
              tick = 13L,
              values =
                Seq(SubsystemChecksum(subsystem = "entities", value = -4211L), SubsystemChecksum(subsystem = "map", value = 981L))
            )
          )
        )
      )
    ),
    "controlRejected" -> serverMessage(
      ServerMessage.Message.ControlOutcome(
        ControlOutcome(outcome =
          ControlOutcome.Outcome.Rejected(
            Rejected(reason = Some(Text(text = "Checkpoints are disabled", key = "owe.loop.checkpoints-disabled")))
          )
        )
      )
    ),
    "failure" -> serverMessage(
      ServerMessage.Message.Failure(
        SessionFailure(reason = Some(Text(text = "The request is invalid", key = "owe.session.invalid-request")))
      )
    )
  )

  val client: SortedMap[String, ClientMessage] = SortedMap(
    "hello" -> clientMessage(ClientMessage.Message.Hello(Hello(language = "en"))),
    "subscribe" -> clientMessage(
      ClientMessage.Message.Subscribe(
        Subscribe(
          space = 0,
          viewport = Some(Rectangle(x = -16, y = 0, width = 48, height = 32)),
          overlays = Seq("transit.desirability"),
          detail = DetailKind.DETAIL_KIND_TILES,
          rate = 10
        )
      )
    ),
    "ack" -> clientMessage(ClientMessage.Message.Ack(Ack(tick = 13L))),
    "inputPlace" -> input(sequence = 1L, action = CorePayload.Action.Place(place)),
    "inputPlaceInSlot" -> input(
      sequence = 2L,
      action = CorePayload.Action.Place(
        PlaceAction(`type` = "transit.house", x = 0, y = 0, slot = Some(SlotRecord(parent = house, index = 2)))
      )
    ),
    "inputDemolish" -> input(
      sequence = 3L,
      action = CorePayload.Action.Demolish(DemolishAction(x = 2, y = 3, width = 2, height = 2))
    ),
    "inputPlaceLine" -> input(
      sequence = 4L,
      action = CorePayload.Action.PlaceLine(
        PlaceLineAction(`type` = road, fromX = 0, fromY = 0, toX = 5, toY = 3, routing = 1)
      )
    ),
    "inputPlaceArea" -> input(
      sequence = 5L,
      action = CorePayload.Action.PlaceArea(PlaceAreaAction(`type` = road, x = 1, y = 1, width = 3, height = 2))
    ),
    "inputUndo" -> input(sequence = 6L, action = CorePayload.Action.Undo(UndoAction(sequence = 1L))),
    "inputModule" -> clientMessage(
      ClientMessage.Message.Input(
        Input(
          sequence = 7L,
          space = 0,
          payload = Input.Payload.Module(
            ModulePayload(kind = "transit.boost", target = Some(house), body = ByteString.copyFrom(Array[Byte](1, 2, 3)))
          )
        )
      )
    ),
    "inputModuleWithoutTarget" -> clientMessage(
      ClientMessage.Message.Input(
        Input(sequence = 8L, space = 1, payload = Input.Payload.Module(ModulePayload(kind = "transit.boost")))
      )
    ),
    "probe" -> clientMessage(
      ClientMessage.Message.Probe(
        Probe(sequence = 1L, space = 0, action = Some(CorePayload(action = CorePayload.Action.Place(place))))
      )
    ),
    "inspect" -> clientMessage(ClientMessage.Message.Inspect(Inspect(entities = Seq(house, walker)))),
    "trace" -> clientMessage(ClientMessage.Message.Trace(Trace(entities = Seq(walker)))),
    "pause" -> control(Control.Command.Pause(Pause())),
    "resume" -> control(Control.Command.Resume(Resume())),
    "step" -> control(Control.Command.Step(Step(ticks = 5))),
    "speed" -> control(Control.Command.Speed(Speed(percent = 200))),
    "checkpoint" -> control(Control.Command.Checkpoint(TakeCheckpoint())),
    "replayFrom" -> control(Control.Command.ReplayFrom(ReplayFrom(tick = 10L))),
    "checksums" -> control(Control.Command.Checksums(RequestChecksums()))
  )
}
