package io.github.sndnv.owe.app

import io.github.sndnv.owe.api.core.SpaceId
import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.module.ModuleId
import io.github.sndnv.owe.game.testbed.TestbedModule
import io.github.sndnv.owe.game.testbed.transit.TransitLayout
import io.github.sndnv.owe.protocol.input.CorePayload
import io.github.sndnv.owe.protocol.input.ModulePayload
import io.github.sndnv.owe.protocol.input.PlaceAction
import io.github.sndnv.owe.protocol.session.Accepted
import io.github.sndnv.owe.protocol.session.Ack
import io.github.sndnv.owe.protocol.session.CapabilityKind
import io.github.sndnv.owe.protocol.session.CheckpointTaken
import io.github.sndnv.owe.protocol.session.ClientMessage
import io.github.sndnv.owe.protocol.session.Control
import io.github.sndnv.owe.protocol.session.ControlOutcome
import io.github.sndnv.owe.protocol.session.DetailKind
import io.github.sndnv.owe.protocol.session.Hello
import io.github.sndnv.owe.protocol.session.Input
import io.github.sndnv.owe.protocol.session.InputOutcome
import io.github.sndnv.owe.protocol.session.Rectangle
import io.github.sndnv.owe.protocol.session.ReplayFrom
import io.github.sndnv.owe.protocol.session.Replayed
import io.github.sndnv.owe.protocol.session.RequestChecksums
import io.github.sndnv.owe.protocol.session.ServerMessage
import io.github.sndnv.owe.protocol.session.SessionCodec
import io.github.sndnv.owe.protocol.session.Snapshot
import io.github.sndnv.owe.protocol.session.SpaceDescription
import io.github.sndnv.owe.protocol.session.Step
import io.github.sndnv.owe.protocol.session.Subscribe
import io.github.sndnv.owe.protocol.session.TakeCheckpoint
import io.github.sndnv.owe.simulation.Simulation
import io.github.sndnv.owe.simulation.SimulationSettings
import io.github.sndnv.owe.transport.ws.WebSocketServer
import org.scalatest.concurrent.Eventually
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.scalatest.time.Seconds
import org.scalatest.time.Span

import java.net.ServerSocket
import java.net.Socket
import java.net.URI
import java.net.http.HttpClient
import java.net.http.HttpRequest
import java.net.http.HttpResponse
import java.net.http.WebSocket
import java.nio.charset.StandardCharsets
import java.nio.file.Files
import java.util.concurrent.CompletionStage
import java.util.concurrent.ConcurrentLinkedQueue
import java.util.concurrent.LinkedBlockingQueue
import java.util.concurrent.TimeUnit
import java.util.logging.Handler
import java.util.logging.Level
import java.util.logging.LogRecord
import java.util.logging.Logger
import scala.annotation.tailrec
import scala.collection.mutable
import scala.concurrent.Await
import scala.concurrent.Promise
import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*
import scala.util.Try
import scala.util.Using

class ApplicationSpec extends AnyFlatSpec with Matchers with Eventually {
  import ApplicationSpec.Client
  import ApplicationSpec.control
  import ApplicationSpec.core
  import ApplicationSpec.get
  import ApplicationSpec.hello
  import ApplicationSpec.logged
  import ApplicationSpec.module
  import ApplicationSpec.moduleOf
  import ApplicationSpec.placedOf
  import ApplicationSpec.resource
  import ApplicationSpec.subscribe

  "An application" should "serve the transit testbed and the debug client" in {
    val application = Main.launch(Vector("owe.app.server.port = 0"))
    try {
      val client = Client.connect(application.port)
      client.send(hello)
      val welcome = client.await { case ServerMessage.Message.Welcome(welcome) => welcome }
      client.send(subscribe(width = 48, height = 32))
      val full = client.await { case ServerMessage.Message.Snapshot(snapshot) if snapshot.full => snapshot }
      client.send(
        core(
          sequence = 1L,
          action = CorePayload.Action.Place(PlaceAction(`type` = "testbed-transit.road", x = 27, y = 11))
        )
      )
      val placing = client.await { case ServerMessage.Message.InputOutcome(outcome) => outcome }
      val placed = client.await {
        case ServerMessage.Message.Snapshot(snapshot) if !snapshot.full && snapshot.upserts.nonEmpty => snapshot
      }
      client.send(module(sequence = 2L, kind = "testbed-transit.unknown", target = None))
      val unknown = client.await { case ServerMessage.Message.InputOutcome(outcome) => outcome }
      client.send(control(Control.Command.Step(Step(ticks = 60))))
      client.await { case ServerMessage.Message.Snapshot(snapshot) if snapshot.tick == 60L => snapshot }
      client.send(control(Control.Command.Checkpoint(TakeCheckpoint())))
      val checkpoint = client.await { case ServerMessage.Message.ControlOutcome(outcome) => outcome }
      client.send(control(Control.Command.Checksums(RequestChecksums())))
      val checksums = client.await { case ServerMessage.Message.ControlOutcome(outcome) => outcome }
      client.send(control(Control.Command.Step(Step(ticks = 5))))
      client.await { case ServerMessage.Message.Snapshot(snapshot) if snapshot.tick == 65L => snapshot }
      client.send(control(Control.Command.ReplayFrom(ReplayFrom(tick = 60L))))
      val replayed = client.await { case ServerMessage.Message.ControlOutcome(outcome) => outcome }
      val restored = client.await { case ServerMessage.Message.Snapshot(snapshot) if snapshot.full => snapshot }
      client.send(control(Control.Command.Checksums(RequestChecksums())))
      val replayedChecksums = client.await { case ServerMessage.Message.ControlOutcome(outcome) => outcome }

      welcome.module shouldBe "testbed-transit"
      welcome.spaces shouldBe Seq(SpaceDescription(id = 0, width = 48, height = 32))
      welcome.capabilities should contain theSameElementsAs CapabilityKind.values.filterNot(_.isCapabilityKindUnspecified)
      welcome.actionKinds shouldBe empty
      welcome.getLoop.paused shouldBe true
      full.tick shouldBe 0L
      placedOf(full) shouldBe TransitLayout.SingleDistrict.structures
        .map(structure => (structure.entityType, structure.origin.x, structure.origin.y))
        .sorted
      placing shouldBe InputOutcome(sequence = 1L, outcome = InputOutcome.Outcome.Accepted(Accepted()))
      placedOf(placed) shouldBe Vector(("testbed-transit.road", 27, 11))
      unknown.sequence shouldBe 2L
      unknown.outcome.isRejected shouldBe true
      client.received.collect { case ServerMessage.Message.Snapshot(snapshot) =>
        snapshot.upserts.count(_.body.isMobile)
      }.sum should be > 0
      checkpoint shouldBe ControlOutcome(outcome = ControlOutcome.Outcome.Checkpoint(CheckpointTaken(tick = 60L)))
      checksums.getChecksums.tick shouldBe 60L
      checksums.getChecksums.values should not be empty
      replayed shouldBe ControlOutcome(outcome = ControlOutcome.Outcome.Replayed(Replayed(tick = 60L)))
      restored.tick shouldBe 60L
      replayedChecksums shouldBe checksums
      Seq("/" -> "index.html", "/main.js" -> "main.js", "/style.css" -> "style.css").foreach { (path, file) =>
        val response = get(port = application.port, path = path)
        response.statusCode shouldBe 200
        response.body shouldBe resource(s"owe/debug/$file")
      }
      get(port = application.port, path = "/").headers.firstValue("Content-Type").get should startWith("text/html")
      get(port = application.port, path = "/main.js").headers.firstValue("Content-Type").get should startWith("text/javascript")
    } finally {
      application.stop()
    }
  }

  it should "load other scenarios and apply module actions" in {
    val application = Main.launch(
      Vector(
        "owe.app.server.port = 0",
        "owe.app.module.id = testbed-town",
        "owe.app.scenario.path = owe/scenarios/testbed-town.save"
      )
    )
    try {
      val client = Client.connect(application.port)
      client.send(hello)
      val welcome = client.await { case ServerMessage.Message.Welcome(welcome) => welcome }
      client.send(subscribe(width = 32, height = 32))
      client.await { case ServerMessage.Message.Snapshot(snapshot) if snapshot.full => snapshot }
      client.send(
        core(
          sequence = 1L,
          action = CorePayload.Action.Place(PlaceAction(`type` = "testbed-town.home", x = 6, y = 13))
        )
      )
      val placing = client.await { case ServerMessage.Message.InputOutcome(outcome) => outcome }
      val home = client.await {
        case ServerMessage.Message.Snapshot(snapshot) if snapshot.upserts.exists(_.`type` == "testbed-town.home") =>
          snapshot.upserts.find(_.`type` == "testbed-town.home").map(_.id).get
      }
      client.send(module(sequence = 2L, kind = "testbed-town.celebrate", target = Some(home)))
      val celebrating = client.await { case ServerMessage.Message.InputOutcome(outcome) => outcome }

      welcome.module shouldBe "testbed-town"
      welcome.spaces shouldBe Seq(SpaceDescription(id = 0, width = 32, height = 32))
      welcome.actionKinds shouldBe Seq("testbed-town.celebrate")
      placing shouldBe InputOutcome(sequence = 1L, outcome = InputOutcome.Outcome.Accepted(Accepted()))
      celebrating shouldBe InputOutcome(sequence = 2L, outcome = InputOutcome.Outcome.Accepted(Accepted()))
    } finally {
      application.stop()
    }
  }

  it should "warn when the scenario was saved with another module configuration, and run heavy mode checks" in {
    val application = Application(
      AppSettingsSpec.settings(
        "owe.app.server.port = 0",
        """owe.app.module.overrides = ["testbed-transit.parameters.service-range = 3"]""",
        "owe.app.heavy-mode { enabled = true, interval = 2 }"
      )
    )
    try {
      val records = logged {
        application.start()
        application.loop.step(6)
        eventually(timeout(Span(10, Seconds)))(application.loop.tick shouldBe Tick(6L))
      }

      application.loop.failure shouldBe None
      records.map(record => (record.getLevel, record.getMessage)) should contain(
        Level.WARNING -> "The scenario was saved with another engine behavior, module behavior or configuration of module [testbed-transit]; the simulation may differ from the saved one"
      )
    } finally {
      application.stop()
    }
  }

  it should "log loop failures with their cause" in {
    val failures = Application.FailureLog()
    val error = IllegalStateException("broken")
    val simulation = Simulation.create(
      module = TestbedModule(clusters = 1),
      seed = 1L,
      spaces = Seq(SpaceId(0)),
      settings = SimulationSettings(partitions = 1, wheelSize = 64, initialCapacity = 64)
    )

    val records = logged {
      failures.submitted(inputs = Seq.empty, results = Seq.empty)
      failures.stepped(simulation)
      failures.failed(error)
    }

    records.map(record => (record.getLevel, record.getMessage, record.getThrown)) shouldBe Vector(
      (Level.SEVERE, "The simulation loop failed; sessions were closed", error)
    )
  }

  it should "load scenarios from files" in {
    val file = Files.createTempFile("owe-", ".save")
    try {
      Files.write(
        file,
        Using.resource(getClass.getClassLoader.getResourceAsStream("owe/scenarios/testbed-town.save"))(_.readAllBytes())
      )
      val application = Application(
        AppSettingsSpec.settings(
          "owe.app.server.port = 0",
          "owe.app.module.id = testbed-town",
          s"""owe.app.scenario { source = file, path = "$file" }"""
        )
      )
      try {
        application.start()

        moduleOf(application) shouldBe ModuleId("testbed-town")
      } finally {
        application.stop()
      }
    } finally {
      Files.delete(file)
    }
  }

  it should "not start without its scenario, its module or a valid heavy mode interval, and leave nothing running" in {
    val port = Using.resource(ServerSocket(0))(_.getLocalPort)
    val failures = Seq(
      "owe.app.scenario.path = owe/scenarios/missing.save",
      "owe.app.module.id = unknown",
      "owe.app.heavy-mode { enabled = true, interval = 0 }"
    ).map { setting =>
      val application = Application(AppSettingsSpec.settings(s"owe.app.server.port = $port", setting))
      val failure = intercept[IllegalArgumentException](application.start())
      application.stop()
      failure.getMessage
    }

    failures.head shouldBe "Scenario [owe/scenarios/missing.save] not found"
    failures(1) should startWith("Module [unknown] is not registered")
    failures(2) shouldBe "requirement failed: Heavy mode interval must be positive but [0] provided"
    Try(Using.resource(Socket("127.0.0.1", port))(_ => ())).isFailure shouldBe true
  }

  it should "give its address with brackets around IPv6 hosts" in {
    Application.address(host = "::1", port = 8080) shouldBe "http://[::1]:8080/"
    Application.address(host = "127.0.0.1", port = 8080) shouldBe "http://127.0.0.1:8080/"
  }
}

object ApplicationSpec {
  val Http: HttpClient = HttpClient.newHttpClient()

  val Timeout: FiniteDuration = 30.seconds

  val hello: ClientMessage.Message = ClientMessage.Message.Hello(Hello(language = "en"))

  def subscribe(width: Int, height: Int): ClientMessage.Message =
    ClientMessage.Message.Subscribe(
      Subscribe(
        space = 0,
        viewport = Some(Rectangle(x = 0, y = 0, width = width, height = height)),
        detail = DetailKind.DETAIL_KIND_TILES,
        rate = 10
      )
    )

  def core(sequence: Long, action: CorePayload.Action): ClientMessage.Message =
    ClientMessage.Message.Input(Input(sequence = sequence, space = 0, payload = Input.Payload.Core(CorePayload(action))))

  def module(sequence: Long, kind: String, target: Option[Long]): ClientMessage.Message =
    ClientMessage.Message.Input(
      Input(sequence = sequence, space = 0, payload = Input.Payload.Module(ModulePayload(kind = kind, target = target)))
    )

  def control(command: Control.Command): ClientMessage.Message =
    ClientMessage.Message.Control(Control(command))

  def placedOf(snapshot: Snapshot): Vector[(String, Int, Int)] =
    snapshot.upserts
      .filter(_.body.isPlaced)
      .map(record => (record.`type`, record.getPlaced.x, record.getPlaced.y))
      .toVector
      .sorted

  def logged[A](action: => A): Vector[LogRecord] = {
    val records = ConcurrentLinkedQueue[LogRecord]()
    val handler = new Handler {
      override def publish(record: LogRecord): Unit = records.add(record): Unit

      override def flush(): Unit = ()

      override def close(): Unit = ()
    }
    val logger = Logger.getLogger("owe.app")
    logger.addHandler(handler)
    try action
    finally logger.removeHandler(handler)
    records.asScala.toVector
  }

  def moduleOf(application: Application): ModuleId = {
    val result = Promise[ModuleId]()
    application.loop.execute(access => result.success(access.simulation.module.id): Unit)
    Await.result(result.future, Timeout)
  }

  def get(port: Int, path: String): HttpResponse[String] =
    Http.send(HttpRequest.newBuilder(URI.create(s"http://127.0.0.1:$port$path")).build(), HttpResponse.BodyHandlers.ofString())

  def resource(path: String): String =
    Using.resource(getClass.getClassLoader.getResourceAsStream(path))(stream =>
      new String(stream.readAllBytes(), StandardCharsets.UTF_8)
    )

  final class Client(socket: WebSocket, texts: LinkedBlockingQueue[String]) {
    val received: mutable.ArrayBuffer[ServerMessage.Message] = mutable.ArrayBuffer.empty
    private val unread: mutable.ArrayBuffer[ServerMessage.Message] = mutable.ArrayBuffer.empty

    def send(message: ClientMessage.Message): Unit =
      socket.sendText(SessionCodec.toJson(ClientMessage(message = message)), true).get(10L, TimeUnit.SECONDS): Unit

    def await[A](pick: PartialFunction[ServerMessage.Message, A]): A = {
      val deadline = System.nanoTime() + Timeout.toNanos
      @tailrec
      def take(): A =
        unread.indexWhere(pick.isDefinedAt) match {
          case -1 =>
            unread += next(deadline)
            take()
          case index =>
            pick(unread.remove(index))
        }
      take()
    }

    private def next(deadline: Long): ServerMessage.Message = {
      val text = Option(texts.poll(deadline - System.nanoTime(), TimeUnit.NANOSECONDS))
        .getOrElse(throw AssertionError("No expected message arrived in time"))
      val message = SessionCodec.serverFromJson(text).get.message
      received += message
      message match {
        case ServerMessage.Message.Snapshot(snapshot) => send(ClientMessage.Message.Ack(Ack(tick = snapshot.tick)))
        case _                                        => ()
      }
      message
    }
  }

  object Client {
    def connect(port: Int): Client = {
      val listener = Listener()
      Client(
        socket = Http
          .newWebSocketBuilder()
          .buildAsync(URI.create(s"ws://127.0.0.1:$port${WebSocketServer.Path}"), listener)
          .get(10L, TimeUnit.SECONDS),
        texts = listener.texts
      )
    }

    final class Listener extends WebSocket.Listener {
      val texts: LinkedBlockingQueue[String] = LinkedBlockingQueue()
      private val partial: StringBuilder = StringBuilder()

      override def onText(socket: WebSocket, data: CharSequence, last: Boolean): CompletionStage[?] = {
        partial.append(data)
        if (last) {
          texts.add(partial.result()): Unit
          partial.clear()
        }
        socket.request(1L)
        null
      }
    }
  }
}
