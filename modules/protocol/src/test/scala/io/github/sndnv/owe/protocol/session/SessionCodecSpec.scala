package io.github.sndnv.owe.protocol.session

import com.google.protobuf.ByteString
import io.github.sndnv.owe.protocol.input.CorePayload
import io.github.sndnv.owe.protocol.input.DemolishAction
import io.github.sndnv.owe.protocol.input.ModulePayload
import io.github.sndnv.owe.protocol.input.PlaceAction
import io.github.sndnv.owe.protocol.input.SlotRecord
import io.github.sndnv.owe.protocol.save.ColumnKind
import io.github.sndnv.owe.protocol.save.ColumnSection
import org.scalatest.TryValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import scalapb.descriptors.Descriptor
import scalapb.json4s.JsonFormatException

import scala.util.Success

class SessionCodecSpec extends AnyFlatSpec with Matchers with TryValues {
  import SessionCodecSpec.cases
  import SessionCodecSpec.clientMessages
  import SessionCodecSpec.serverMessages

  "A SessionCodec" should "keep every client and server message through binary round trips" in {
    clientMessages.foreach(message => ClientMessage.parseFrom(message.toByteArray) shouldBe message)
    serverMessages.foreach(message => ServerMessage.parseFrom(message.toByteArray) shouldBe message)
  }

  it should "keep every client and server message through JSON round trips" in {
    clientMessages.foreach(message => SessionCodec.clientFromJson(SessionCodec.toJson(message)) shouldBe Success(message))
    serverMessages.foreach(message => SessionCodec.serverFromJson(SessionCodec.toJson(message)) shouldBe Success(message))
  }

  it should "be checked with every case of every message" in {
    clientMessages.map(_.message.number).distinct.sorted shouldBe cases(ClientMessage.scalaDescriptor)
    clientMessages.flatMap(_.message.input).map(_.payload.number).distinct.sorted shouldBe cases(Input.scalaDescriptor)
    clientMessages.flatMap(_.message.control).map(_.command.number).distinct.sorted shouldBe cases(Control.scalaDescriptor)
    serverMessages.map(_.message.number).distinct.sorted shouldBe cases(ServerMessage.scalaDescriptor)
    serverMessages.flatMap(_.message.snapshot).flatMap(_.upserts).map(_.body.number).distinct.sorted shouldBe
      0 +: cases(EntityRecord.scalaDescriptor)
    serverMessages.flatMap(_.message.inputOutcome).map(_.outcome.number).distinct.sorted shouldBe
      cases(InputOutcome.scalaDescriptor)
    serverMessages.flatMap(_.message.probeOutcome).map(_.outcome.number).distinct.sorted shouldBe
      cases(ProbeOutcome.scalaDescriptor)
    serverMessages.flatMap(_.message.controlOutcome).map(_.outcome.number).distinct.sorted shouldBe
      cases(ControlOutcome.scalaDescriptor)
  }

  it should "write 64-bit numbers as strings, enums by name and every default value" in {
    SessionCodec.toJson(ClientMessage(message = ClientMessage.Message.Ack(Ack(tick = 0L)))) shouldBe
      """{"ack":{"tick":"0"}}"""

    SessionCodec.toJson(
      ClientMessage(
        message = ClientMessage.Message.Subscribe(Subscribe(space = 0, detail = DetailKind.DETAIL_KIND_TILES))
      )
    ) shouldBe """{"subscribe":{"space":0,"overlays":[],"detail":"DETAIL_KIND_TILES","rate":0}}"""

    SessionCodec.toJson(ServerMessage(message = ServerMessage.Message.Snapshot(Snapshot(tick = 3L)))) shouldBe
      """{"snapshot":{"tick":"3","baseTick":"0","space":0,"upserts":[],"removals":[],"chunks":[],"summaries":[],"inspected":[],"hud":[],"full":false,"uninspected":[]}}"""
  }

  it should "read 64-bit numbers given as JSON numbers" in {
    SessionCodec.clientFromJson("""{"ack":{"tick":7}}""") shouldBe
      Success(ClientMessage(message = ClientMessage.Message.Ack(Ack(tick = 7L))))
  }

  it should "reject unknown fields and malformed JSON" in {
    SessionCodec.clientFromJson("""{"ack":{"tick":"1","extra":1}}""").failure.exception shouldBe a[JsonFormatException]
    SessionCodec.serverFromJson("""{"snapshot":""").isFailure shouldBe true
  }
}

object SessionCodecSpec {
  def cases(descriptor: Descriptor): Seq[Int] =
    descriptor.oneofs.flatMap(_.fields).map(_.number).sorted

  private val tile: Tile = Tile(x = 1, y = 2)

  private val text: Text = Text(text = "Not enough money", key = "testbed.rejection.funds")

  private val location: LocationRecord = LocationRecord(layer = "transit.road", x = 3, y = 4)

  private val candidate: CandidateRecord =
    CandidateRecord(`type` = "transit.house", x = 1, y = 2, orientation = 0, variant = 1, footprint = Seq(tile))

  private def control(command: Control.Command): ClientMessage =
    ClientMessage(message = ClientMessage.Message.Control(Control(command = command)))

  val clientMessages: Seq[ClientMessage] = Seq(
    ClientMessage(message = ClientMessage.Message.Hello(Hello(language = "en"))),
    ClientMessage(
      message = ClientMessage.Message.Subscribe(
        Subscribe(
          space = 1,
          viewport = Some(Rectangle(x = 2, y = 3, width = 4, height = 5)),
          overlays = Seq("transit.ground"),
          detail = DetailKind.DETAIL_KIND_CHUNKS,
          rate = 10
        )
      )
    ),
    ClientMessage(message = ClientMessage.Message.Ack(Ack(tick = 42L))),
    ClientMessage(
      message = ClientMessage.Message.Input(
        Input(
          sequence = 7L,
          space = 0,
          payload = Input.Payload.Core(
            CorePayload(action =
              CorePayload.Action.Place(
                PlaceAction(
                  `type` = "transit.house",
                  x = 1,
                  y = 2,
                  orientation = Some(3),
                  slot = Some(SlotRecord(parent = 4L, index = 5))
                )
              )
            )
          )
        )
      )
    ),
    ClientMessage(
      message = ClientMessage.Message.Input(
        Input(
          sequence = 8L,
          space = 0,
          payload = Input.Payload.Module(
            ModulePayload(kind = "transit.festival", target = Some(9L), body = ByteString.copyFrom(Array[Byte](1, 2)))
          )
        )
      )
    ),
    ClientMessage(
      message = ClientMessage.Message.Probe(
        Probe(
          sequence = 9L,
          space = 0,
          action = Some(
            CorePayload(action = CorePayload.Action.Demolish(DemolishAction(x = 1, y = 2, width = 3, height = 4)))
          )
        )
      )
    ),
    ClientMessage(message = ClientMessage.Message.Inspect(Inspect(entities = Seq(1L, 2L)))),
    ClientMessage(message = ClientMessage.Message.Trace(Trace(entities = Seq(3L)))),
    control(Control.Command.Pause(Pause())),
    control(Control.Command.Resume(Resume())),
    control(Control.Command.Step(Step(ticks = 3))),
    control(Control.Command.Speed(Speed(percent = 200))),
    control(Control.Command.Checkpoint(TakeCheckpoint())),
    control(Control.Command.ReplayFrom(ReplayFrom(tick = 10L))),
    control(Control.Command.Checksums(RequestChecksums()))
  )

  val serverMessages: Seq[ServerMessage] = Seq(
    ServerMessage(
      message = ServerMessage.Message.Welcome(
        Welcome(
          engineSchema = 3,
          engineBehavior = 1,
          module = "testbed-transit",
          moduleSchema = 1,
          moduleBehavior = 2,
          player = 0,
          capabilities = Seq(CapabilityKind.CAPABILITY_KIND_OBSERVE, CapabilityKind.CAPABILITY_KIND_DEBUG),
          tickNanos = 50000000L,
          chunkSize = 16,
          spaces = Seq(SpaceDescription(id = 0, width = 48, height = 32)),
          entityTypes = Seq(EntityTypeDescription(name = "transit.house", phase = "Buildings", placed = true, mobile = false)),
          tileLayers = Seq(TileLayerDescription(name = "transit.ground", kind = ColumnKind.COLUMN_KIND_INT)),
          movementLayers = Seq("transit.road"),
          actionKinds = Seq("transit.festival"),
          tick = 12L,
          loop = Some(LoopState(paused = true, speed = 100, checkpoints = Seq(0L, 10L))),
          maxRate = 20
        )
      )
    ),
    ServerMessage(
      message = ServerMessage.Message.Snapshot(
        Snapshot(
          tick = 12L,
          baseTick = 10L,
          space = 0,
          loop = Some(LoopState(paused = false, speed = 200)),
          upserts = Seq(
            EntityRecord(
              id = 1L,
              `type` = "transit.house",
              body = EntityRecord.Body.Placed(
                PlacedRecord(x = 1, y = 2, orientation = 1, variant = 0, footprint = Seq(tile), parent = 0L, faction = 1)
              )
            ),
            EntityRecord(
              id = 2L,
              `type` = "transit.priest",
              body = EntityRecord.Body.Mobile(
                MobileRecord(
                  location = Some(location),
                  status = "Moving",
                  segment = Some(SegmentRecord(from = Some(location), to = Some(location.copy(x = 4)), start = 10L, end = 14L)),
                  target = 1L
                )
              )
            ),
            EntityRecord(id = 3L, `type` = "transit.city")
          ),
          removals = Seq(4L),
          chunks = Seq(
            ChunkRecord(
              x = 0,
              y = 1,
              version = 5L,
              heights = Seq(0, 1),
              layers = Seq(ColumnSection(name = "transit.ground", kind = ColumnKind.COLUMN_KIND_INT, ints = Seq(2, 3)))
            )
          ),
          summaries = Seq(ChunkSummary(x = 1, y = 1, placed = 6, walkers = 7)),
          inspected = Seq(
            InspectedEntity(
              id = 1L,
              `type` = "transit.house",
              fields = Seq(FieldRecord(name = "stock", kind = ColumnKind.COLUMN_KIND_FIXED, raw = 98304L, text = "1.5"))
            )
          ),
          hud = Seq(text),
          full = true,
          uninspected = Seq(5L)
        )
      )
    ),
    ServerMessage(
      message = ServerMessage.Message.InputOutcome(
        InputOutcome(sequence = 7L, outcome = InputOutcome.Outcome.Accepted(Accepted()))
      )
    ),
    ServerMessage(
      message = ServerMessage.Message.InputOutcome(
        InputOutcome(sequence = 8L, outcome = InputOutcome.Outcome.Partial(Partial(skipped = Seq(tile))))
      )
    ),
    ServerMessage(
      message = ServerMessage.Message.InputOutcome(
        InputOutcome(sequence = 9L, outcome = InputOutcome.Outcome.Rejected(Rejected(reason = Some(text))))
      )
    ),
    ServerMessage(
      message = ServerMessage.Message.ProbeOutcome(
        ProbeOutcome(
          sequence = 9L,
          outcome = ProbeOutcome.Outcome.Placing(
            PlacingResult(
              placements = Seq(candidate),
              skipped = Seq(SkippedTile(tile = Some(tile), reason = Some(text))),
              price = 25L
            )
          )
        )
      )
    ),
    ServerMessage(
      message = ServerMessage.Message.ProbeOutcome(
        ProbeOutcome(
          sequence = 10L,
          outcome = ProbeOutcome.Outcome.Demolishing(DemolishingResult(entities = Seq(1L), price = 5L))
        )
      )
    ),
    ServerMessage(
      message = ServerMessage.Message.ProbeOutcome(
        ProbeOutcome(
          sequence = 11L,
          outcome = ProbeOutcome.Outcome.Undoing(UndoingResult(removing = Seq(1L), restoring = Seq(candidate), price = 3L))
        )
      )
    ),
    ServerMessage(
      message = ServerMessage.Message.ProbeOutcome(
        ProbeOutcome(sequence = 12L, outcome = ProbeOutcome.Outcome.Rejected(Rejected(reason = Some(text))))
      )
    ),
    ServerMessage(
      message = ServerMessage.Message.TraceEvents(
        TraceEvents(
          tick = 12L,
          events = Seq(
            TraceEvent(
              entity = 2L,
              kind = TraceKind.TRACE_KIND_WAKE,
              other = 0L,
              reason = WakeReasonKind.WAKE_REASON_KIND_ARRIVED,
              detail = ""
            ),
            TraceEvent(
              entity = 2L,
              kind = TraceKind.TRACE_KIND_MESSAGE_IN,
              other = 1L,
              reason = WakeReasonKind.WAKE_REASON_KIND_UNSPECIFIED,
              detail = "Deliver(3)"
            )
          )
        )
      )
    ),
    ServerMessage(
      message = ServerMessage.Message.Perf(
        Perf(
          tick = 12L,
          ticks = 2,
          inputNanos = 1000L,
          stepNanos = 50000L,
          stages = Seq(StageTime(space = 0, stage = "Motion", count = 3, totalNanos = 2000L, maxNanos = 1500L))
        )
      )
    ),
    ServerMessage(
      message = ServerMessage.Message.ControlOutcome(
        ControlOutcome(outcome = ControlOutcome.Outcome.Checkpoint(CheckpointTaken(tick = 10L)))
      )
    ),
    ServerMessage(
      message = ServerMessage.Message.ControlOutcome(
        ControlOutcome(outcome = ControlOutcome.Outcome.Replayed(Replayed(tick = 10L)))
      )
    ),
    ServerMessage(
      message = ServerMessage.Message.ControlOutcome(
        ControlOutcome(
          outcome = ControlOutcome.Outcome.Checksums(
            ChecksumsReport(tick = 12L, values = Seq(SubsystemChecksum(subsystem = "movement/0", value = -5L)))
          )
        )
      )
    ),
    ServerMessage(
      message = ServerMessage.Message.ControlOutcome(
        ControlOutcome(outcome = ControlOutcome.Outcome.Rejected(Rejected(reason = Some(text))))
      )
    ),
    ServerMessage(message = ServerMessage.Message.Failure(SessionFailure(reason = Some(text), fatal = true)))
  )
}
