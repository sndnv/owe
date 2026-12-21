package io.github.sndnv.owe.transport.loopback

import io.github.sndnv.owe.api.core.SpaceId
import io.github.sndnv.owe.game.testbed.TestbedModule
import io.github.sndnv.owe.protocol.input.CorePayload
import io.github.sndnv.owe.protocol.input.DemolishAction
import io.github.sndnv.owe.protocol.session.ClientMessage
import io.github.sndnv.owe.protocol.session.Control
import io.github.sndnv.owe.protocol.session.DetailKind
import io.github.sndnv.owe.protocol.session.Hello
import io.github.sndnv.owe.protocol.session.Input
import io.github.sndnv.owe.protocol.session.InputOutcome
import io.github.sndnv.owe.protocol.session.Rectangle
import io.github.sndnv.owe.protocol.session.Rejected
import io.github.sndnv.owe.protocol.session.RequestChecksums
import io.github.sndnv.owe.protocol.session.ServerMessage
import io.github.sndnv.owe.protocol.session.Step
import io.github.sndnv.owe.protocol.session.Subscribe
import io.github.sndnv.owe.protocol.session.Text
import io.github.sndnv.owe.runtime.loop.TickLoop
import io.github.sndnv.owe.runtime.session.SessionHub
import io.github.sndnv.owe.runtime.text.TextFormatter
import io.github.sndnv.owe.simulation.Simulation
import io.github.sndnv.owe.simulation.SimulationSettings
import org.scalatest.concurrent.Eventually
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.scalatest.time.Seconds
import org.scalatest.time.Span

import scala.collection.mutable
import scala.concurrent.duration.*

class LoopbackClientSpec extends AnyFlatSpec with Matchers with Eventually {
  import LoopbackClientSpec.Fixture

  "A LoopbackClient" should "exchange protocol messages with a session hub" in {
    val fixture = Fixture()
    val client = LoopbackClient(hub = fixture.hub, capabilities = Set(SessionHub.Capability.Observe))
    val received = mutable.ListBuffer.empty[ServerMessage]
    val thread = fixture.loop.start()

    try {
      client.poll() shouldBe None
      client.send(hello)
      client.send(subscribe)
      eventually(timeout(Span(10, Seconds))) {
        received ++= client.drain()
        received.size shouldBe 2
      }
      fixture.loop.step(1)
      eventually(timeout(Span(10, Seconds)))(client.poll().map(_.getSnapshot.tick) shouldBe Some(1L))

      received.map(message => (message.message.isWelcome, message.message.isSnapshot)) shouldBe Seq((true, false), (false, true))
      received.last.getSnapshot.full shouldBe true
      client.drain() shouldBe empty
      client.closed shouldBe false
    } finally {
      fixture.loop.stop()
      thread.join(10000L)
    }
  }

  it should "carry inputs, controls and their outcomes" in {
    val fixture = Fixture()
    val client = LoopbackClient(hub = fixture.hub, capabilities = SessionHub.Capability.values.toSet)
    val received = mutable.ListBuffer.empty[ServerMessage.Message]
    def control(command: Control.Command): Unit =
      client.send(ClientMessage(message = ClientMessage.Message.Control(Control(command))))
    val thread = fixture.loop.start()

    try {
      client.send(hello)
      client.send(subscribe)
      client.send(
        ClientMessage(
          message = ClientMessage.Message.Input(
            Input(
              sequence = 7L,
              payload = Input.Payload.Core(CorePayload(CorePayload.Action.Demolish(DemolishAction(width = 1, height = 1))))
            )
          )
        )
      )
      control(Control.Command.Step(Step(ticks = 1)))
      eventually(timeout(Span(10, Seconds))) {
        received ++= client.drain().map(_.message)
        received.collect { case ServerMessage.Message.Snapshot(snapshot) => snapshot.tick } should contain(1L)
      }
      control(Control.Command.Checksums(RequestChecksums()))
      eventually(timeout(Span(10, Seconds))) {
        received ++= client.drain().map(_.message)
        received.collect { case ServerMessage.Message.ControlOutcome(outcome) => outcome.getChecksums.tick } shouldBe Seq(1L)
      }

      received.collect { case ServerMessage.Message.InputOutcome(outcome) => outcome } shouldBe Seq(
        InputOutcome(
          sequence = 7L,
          outcome = InputOutcome.Outcome.Rejected(
            Rejected(reason = Some(Text(text = "This space has no map", key = "owe.rejection.no-map")))
          )
        )
      )
      received.collect { case ServerMessage.Message.Snapshot(snapshot) => snapshot.tick }.last shouldBe 1L
    } finally {
      fixture.loop.stop()
      thread.join(10000L)
    }
  }

  it should "report when the hub closed it and when it disconnected" in {
    val fixture = Fixture()
    val rejected = LoopbackClient(hub = fixture.hub, capabilities = Set.empty)
    val leaving = LoopbackClient(hub = fixture.hub, capabilities = Set(SessionHub.Capability.Observe))
    val thread = fixture.loop.start()

    try {
      rejected.send(subscribe)
      eventually(timeout(Span(10, Seconds)))(rejected.closed shouldBe true)
      leaving.closed shouldBe false
      leaving.disconnect()

      rejected.drain().map(message => (message.getFailure.fatal, message.getFailure.getReason.text)) shouldBe Vector(
        (true, "The session must start with a hello")
      )
      leaving.closed shouldBe true
    } finally {
      fixture.loop.stop()
      thread.join(10000L)
    }
  }

  private val hello: ClientMessage = ClientMessage(message = ClientMessage.Message.Hello(Hello(language = "en")))

  private val subscribe: ClientMessage =
    ClientMessage(
      message = ClientMessage.Message.Subscribe(
        Subscribe(
          space = 0,
          viewport = Some(Rectangle(x = 0, y = 0, width = 8, height = 8)),
          detail = DetailKind.DETAIL_KIND_TILES,
          rate = 10
        )
      )
    )
}

object LoopbackClientSpec {
  final class Fixture {
    lazy val hub: SessionHub = SessionHub(
      execute = task => loop.execute(task),
      formatter = TextFormatter(module = TestbedModule.Id, classLoader = classOf[LoopbackClientSpec].getClassLoader),
      settings = SessionHub.Settings(window = 8, maxRate = 30)
    )

    lazy val loop: TickLoop = TickLoop(
      initial = Simulation.create(
        module = TestbedModule(clusters = 1),
        seed = 5L,
        spaces = Seq(SpaceId(0)),
        settings = SimulationSettings(partitions = 1, wheelSize = 64, initialCapacity = 64)
      ),
      settings = TickLoop.Settings(tickDuration = 1.second, latency = 0L, maxCatchUp = 10),
      listeners = Seq(hub)
    )
  }
}
