package io.github.sndnv.owe.transport.ws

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
import io.github.sndnv.owe.protocol.session.Inspect
import io.github.sndnv.owe.protocol.session.Rectangle
import io.github.sndnv.owe.protocol.session.Rejected
import io.github.sndnv.owe.protocol.session.RequestChecksums
import io.github.sndnv.owe.protocol.session.ServerMessage
import io.github.sndnv.owe.protocol.session.SessionCodec
import io.github.sndnv.owe.protocol.session.SessionFailure
import io.github.sndnv.owe.protocol.session.Step
import io.github.sndnv.owe.protocol.session.Subscribe
import io.github.sndnv.owe.protocol.session.Text
import io.github.sndnv.owe.protocol.session.Trace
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

import java.net.URI
import java.net.http.HttpClient
import java.net.http.HttpRequest
import java.net.http.HttpResponse
import java.net.http.WebSocket
import java.net.http.WebSocketHandshakeException
import java.nio.ByteBuffer
import java.nio.charset.StandardCharsets
import java.util.concurrent.CompletableFuture
import java.util.concurrent.CompletionStage
import java.util.concurrent.ExecutionException
import java.util.concurrent.LinkedBlockingQueue
import java.util.concurrent.TimeUnit
import scala.collection.mutable
import scala.concurrent.Await
import scala.concurrent.Promise
import scala.concurrent.duration.*
import scala.util.Try

class WebSocketServerSpec extends AnyFlatSpec with Matchers with Eventually {
  import WebSocketServerSpec.Client
  import WebSocketServerSpec.Fixture
  import WebSocketServerSpec.control
  import WebSocketServerSpec.entitiesOf
  import WebSocketServerSpec.hello
  import WebSocketServerSpec.statusOf
  import WebSocketServerSpec.subscribe

  "A WebSocketServer" should "exchange JSON messages with a session hub" in {
    val fixture = Fixture()

    fixture.running {
      val client = fixture.connect()
      val received = mutable.ListBuffer.empty[ServerMessage.Message]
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
      client.send(control(Control.Command.Step(Step(ticks = 1))))
      eventually(timeout(Span(10, Seconds))) {
        received ++= client.messages().map(_.message)
        received.collect { case ServerMessage.Message.Snapshot(snapshot) => snapshot.tick } should contain(1L)
      }
      client.send(control(Control.Command.Checksums(RequestChecksums())))
      eventually(timeout(Span(10, Seconds))) {
        received ++= client.messages().map(_.message)
        received.collect { case ServerMessage.Message.ControlOutcome(outcome) => outcome.getChecksums.tick } shouldBe Seq(1L)
      }

      received.head.isWelcome shouldBe true
      received.collectFirst { case ServerMessage.Message.Snapshot(snapshot) => snapshot.full } shouldBe Some(true)
      received.collect { case ServerMessage.Message.InputOutcome(outcome) => outcome } shouldBe Seq(
        InputOutcome(
          sequence = 7L,
          outcome = InputOutcome.Outcome.Rejected(
            Rejected(reason = Some(Text(text = "This space has no map", key = "owe.rejection.no-map")))
          )
        )
      )
      client.closed.isDone shouldBe false
    }
  }

  it should "keep sessions apart and close the sockets of sessions the hub failed" in {
    val fixture = Fixture()

    fixture.running {
      val failing = fixture.connect()
      val staying = fixture.connect()
      failing.send(subscribe)
      staying.send(hello)
      staying.send(subscribe)

      failing.closed.get(10L, TimeUnit.SECONDS) shouldBe 1000
      eventually(timeout(Span(10, Seconds)))(failing.texts.size shouldBe 1)
      failing.messages().map(_.message) shouldBe Vector(
        ServerMessage.Message.Failure(
          SessionFailure(
            reason = Some(Text(text = "The session must start with a hello", key = "owe.session.hello-required")),
            fatal = true
          )
        )
      )
      staying.send(control(Control.Command.Step(Step(ticks = 1))))
      val received = mutable.ListBuffer.empty[ServerMessage.Message]
      eventually(timeout(Span(10, Seconds))) {
        received ++= staying.messages().map(_.message)
        received.collect { case ServerMessage.Message.Snapshot(snapshot) => snapshot.tick } should contain(1L)
      }

      received.head.isWelcome shouldBe true
      received.collect { case ServerMessage.Message.Snapshot(snapshot) => snapshot.tick }.head shouldBe 0L
      received.exists(_.isFailure) shouldBe false
      staying.closed.isDone shouldBe false
    }
  }

  it should "send messages larger than the default limit of a text message" in {
    val fixture = Fixture(clusters = 40)

    fixture.running {
      val entities = fixture.onLoop(access => entitiesOf(access.simulation))
      val client = fixture.connect()
      client.send(hello)
      client.send(subscribe)
      eventually(timeout(Span(10, Seconds)))(client.texts.size shouldBe 2)
      client.messages(): Unit
      client.send(ClientMessage(message = ClientMessage.Message.Inspect(Inspect(entities = entities))))
      eventually(timeout(Span(10, Seconds)))(client.texts.size shouldBe 1)
      val text = client.texts.peek()

      text.length should be > 65536
      client.messages().map(_.getSnapshot.inspected.map(_.id)) shouldBe Vector(entities)
    }
  }

  it should "treat malformed and binary frames as invalid requests" in {
    val fixture = Fixture()

    fixture.running {
      val client = fixture.connect()
      client.send(hello)
      client.socket.sendText("{", true).get(10L, TimeUnit.SECONDS): Unit
      client.socket.sendBinary(ByteBuffer.wrap(Array[Byte](1, 2, 3)), true).get(10L, TimeUnit.SECONDS): Unit
      client.send(subscribe)
      val received = mutable.ListBuffer.empty[ServerMessage.Message]
      eventually(timeout(Span(10, Seconds))) {
        received ++= client.messages().map(_.message)
        received.size shouldBe 4
      }

      received.head.isWelcome shouldBe true
      received.slice(1, 3) shouldBe Vector.fill(2)(
        ServerMessage.Message.Failure(
          SessionFailure(reason = Some(Text(text = "The request is invalid", key = "owe.session.invalid-request")))
        )
      )
      received.last.isSnapshot shouldBe true
      client.closed.isDone shouldBe false
    }
  }

  it should "disconnect sessions whose sockets closed or failed" in {
    val fixture = Fixture()

    fixture.running {
      val entities = fixture.onLoop(access => entitiesOf(access.simulation))
      val closing = fixture.connect()
      val oversized = fixture.connect()
      Seq(closing -> entities.head, oversized -> entities.last).foreach { case (client, entity) =>
        client.send(hello)
        client.send(ClientMessage(message = ClientMessage.Message.Trace(Trace(entities = Seq(entity)))))
      }
      eventually(timeout(Span(10, Seconds))) {
        fixture.onLoop(_ => fixture.hub.watched.toSeq.map(_.value)) shouldBe Seq(entities.head, entities.last)
      }
      closing.socket.sendClose(WebSocket.NORMAL_CLOSURE, "").get(10L, TimeUnit.SECONDS): Unit
      eventually(timeout(Span(10, Seconds))) {
        fixture.onLoop(_ => fixture.hub.watched.toSeq.map(_.value)) shouldBe Seq(entities.last)
      }
      oversized.socket.sendText("x" * 70000, true).get(10L, TimeUnit.SECONDS): Unit

      oversized.closed.get(10L, TimeUnit.SECONDS) shouldBe 1009
      eventually(timeout(Span(10, Seconds))) {
        fixture.onLoop(_ => fixture.hub.watched) shouldBe empty
      }
    }
  }

  it should "disconnect sessions that stop reading once too many messages are waiting to be sent" in {
    val fixture = Fixture(maxOutgoingFrames = 4)

    fixture.running {
      val entities = fixture.onLoop(access => entitiesOf(access.simulation))
      val stalled = fixture.connect(reading = false)
      stalled.send(hello)
      stalled.send(ClientMessage(message = ClientMessage.Message.Trace(Trace(entities = Seq(entities.head)))))
      eventually(timeout(Span(10, Seconds))) {
        fixture.onLoop(_ => fixture.hub.watched.toSeq.map(_.value)) shouldBe Seq(entities.head)
      }

      val disconnected = Iterator.from(1).take(200).exists { _ =>
        Try((1 to 1000).foreach(_ => stalled.send(hello)))
        fixture.onLoop(_ => fixture.hub.watched).isEmpty
      }

      disconnected shouldBe true
    }
  }

  it should "close the sockets when it stops" in {
    val fixture = Fixture()

    fixture.running {
      val client = fixture.connect()
      client.send(hello)
      eventually(timeout(Span(10, Seconds)))(client.texts.size shouldBe 1)
      fixture.server.stop()

      client.closed.get(10L, TimeUnit.SECONDS) shouldBe 1001
    }
  }

  it should "close sockets that stayed idle for longer than the idle timeout" in {
    val fixture = Fixture(idleTimeout = 300.millis)

    fixture.running {
      val client = fixture.connect()

      client.closed.get(10L, TimeUnit.SECONDS) shouldBe 1001
    }
  }

  it should "accept upgrades without an origin or from its own origin only" in {
    val fixture = Fixture()

    fixture.running {
      val port = fixture.server.port
      val accepted = Seq(fixture.connect(), fixture.connect(origin = Some(s"http://127.0.0.1:$port")))
      val rejected = Seq(s"http://localhost:$port", "http://127.0.0.1:1", "null", "http://127.0.0.1:x").map { origin =>
        statusOf(intercept[ExecutionException](fixture.connect(origin = Some(origin))))
      }

      accepted.foreach { client =>
        client.send(hello)
        eventually(timeout(Span(10, Seconds)))(client.messages().map(_.message.isWelcome) shouldBe Vector(true))
      }
      rejected shouldBe Seq(403, 403, 403, 403)
    }
  }

  it should "answer only requests addressed to its allowed hosts" in {
    val fixture = Fixture(allowedHosts = Vector("localhost"))

    fixture.running {
      val accepted = fixture.connect(host = "localhost")
      val refused = statusOf(intercept[ExecutionException](fixture.connect()))
      val pages = Seq("localhost", "127.0.0.1").map(host => fixture.get(path = "/", host = host).statusCode())
      accepted.send(hello)

      eventually(timeout(Span(10, Seconds)))(accepted.messages().map(_.message.isWelcome) shouldBe Vector(true))
      refused shouldBe 404
      pages shouldBe Seq(200, 404)
    }
  }

  it should "serve static files that browsers do not store" in {
    val fixture = Fixture()

    fixture.running {
      val index = fixture.get(path = "/")
      val script = fixture.get(path = "/scripts/main.js")

      index.statusCode() shouldBe 200
      index.body() shouldBe WebSocketServerSpec.resource("owe/files/index.html")
      script.statusCode() shouldBe 200
      script.headers().firstValue("Content-Type").orElse("") should startWith("text/javascript")
      script.body() shouldBe WebSocketServerSpec.resource("owe/files/scripts/main.js")
      Seq(index, script).map(_.headers().firstValue("Cache-Control").orElse("")) shouldBe Seq("no-store", "no-store")
      Seq("/missing.js", "/scripts/", WebSocketServer.Path).map(path => fixture.get(path = path).statusCode()) shouldBe
        Seq(404, 403, 404)
    }
  }

  it should "run its tasks on virtual threads" in {
    val pool = WebSocketServer.threads()
    val virtual = CompletableFuture[Boolean]()
    pool.start()

    try {
      pool.execute(() => virtual.complete(Thread.currentThread().isVirtual): Unit)

      virtual.get(10L, TimeUnit.SECONDS) shouldBe true
      pool.getName shouldBe "owe-ws"
    } finally {
      pool.stop()
    }
  }

  it should "reject invalid settings and missing static files" in {
    val settings = Fixture.settings(idleTimeout = 1.minute)

    an[IllegalArgumentException] should be thrownBy settings.copy(allowedHosts = Vector.empty)
    Seq(-1, 65536).foreach(port => an[IllegalArgumentException] should be thrownBy settings.copy(port = port))
    an[IllegalArgumentException] should be thrownBy settings.copy(idleTimeout = (-1).millis)
    an[IllegalArgumentException] should be thrownBy settings.copy(maxOutgoingFrames = 0)
    settings.copy(port = 65535).port shouldBe 65535
    settings.copy(idleTimeout = 0.millis).idleTimeout shouldBe 0.millis
    settings.copy(maxOutgoingFrames = 1).maxOutgoingFrames shouldBe 1
    val missing = intercept[IllegalArgumentException](
      WebSocketServer(
        hub = Fixture().hub,
        capabilities = Set.empty,
        settings = settings.copy(resources = "owe/missing")
      )
    )
    missing.getMessage shouldBe "Static files [owe/missing] not found"
  }
}

object WebSocketServerSpec {
  val http: HttpClient = HttpClient.newHttpClient()

  val hello: ClientMessage = ClientMessage(message = ClientMessage.Message.Hello(Hello(language = "en")))

  val subscribe: ClientMessage =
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

  def control(command: Control.Command): ClientMessage =
    ClientMessage(message = ClientMessage.Message.Control(Control(command)))

  def entitiesOf(simulation: Simulation): Vector[Long] =
    simulation.inspect(SpaceId(0)) { view =>
      val found = mutable.ListBuffer.empty[Long]
      simulation.module.entityTypes.foreach(entityType => view.foreach(entityType)(found += _.value))
      found.toVector.sorted
    }

  def resource(path: String): String = {
    val stream = classOf[WebSocketServerSpec].getClassLoader.getResourceAsStream(path)
    try new String(stream.readAllBytes(), StandardCharsets.UTF_8)
    finally stream.close()
  }

  def statusOf(failure: ExecutionException): Int =
    failure.getCause match {
      case handshake: WebSocketHandshakeException => handshake.getResponse.statusCode()
      case other                                  => throw IllegalStateException(s"Unexpected failure [$other]", other)
    }

  final class Fixture(clusters: Int, idleTimeout: FiniteDuration, maxOutgoingFrames: Int, allowedHosts: Vector[String]) {
    lazy val hub: SessionHub = SessionHub(
      execute = task => loop.execute(task),
      formatter = TextFormatter(module = TestbedModule.Id, classLoader = classOf[WebSocketServerSpec].getClassLoader),
      settings = SessionHub.Settings(window = 8, maxRate = 30)
    )

    lazy val loop: TickLoop = TickLoop(
      initial = Simulation.create(
        module = TestbedModule(clusters = clusters),
        seed = 5L,
        spaces = Seq(SpaceId(0)),
        settings = SimulationSettings(partitions = 1, wheelSize = 64, initialCapacity = 64)
      ),
      settings = TickLoop.Settings(tickDuration = 1.second, latency = 0L, maxCatchUp = 10),
      listeners = Seq(hub)
    )

    lazy val server: WebSocketServer = WebSocketServer(
      hub = hub,
      capabilities = SessionHub.Capability.values.toSet,
      settings = Fixture.settings(idleTimeout = idleTimeout, maxOutgoingFrames = maxOutgoingFrames, allowedHosts = allowedHosts)
    )

    def running[A](test: => A): A = {
      val thread = loop.start()
      server.start()
      try test
      finally {
        server.stop()
        loop.stop()
        thread.join(10000L)
      }
    }

    def connect(origin: Option[String] = None, reading: Boolean = true, host: String = Fixture.Host): Client = {
      val received = Client.Received(reading)
      val builder = http.newWebSocketBuilder()
      origin.foreach(value => builder.header("Origin", value))
      Client(
        socket = builder
          .buildAsync(URI.create(s"ws://$host:${server.port}${WebSocketServer.Path}"), received)
          .get(10L, TimeUnit.SECONDS),
        received = received
      )
    }

    def get(path: String, host: String = Fixture.Host): HttpResponse[String] =
      http.send(
        HttpRequest.newBuilder(URI.create(s"http://$host:${server.port}$path")).build(),
        HttpResponse.BodyHandlers.ofString()
      )

    def onLoop[A](read: TickLoop.Access => A): A = {
      val result = Promise[A]()
      loop.execute(access => result.success(read(access)): Unit)
      Await.result(result.future, 10.seconds)
    }
  }

  object Fixture {
    val Host: String = "127.0.0.1"

    def apply(
      clusters: Int = 1,
      idleTimeout: FiniteDuration = 1.minute,
      maxOutgoingFrames: Int = 1024,
      allowedHosts: Vector[String] = Vector(Host)
    ): Fixture =
      new Fixture(
        clusters = clusters,
        idleTimeout = idleTimeout,
        maxOutgoingFrames = maxOutgoingFrames,
        allowedHosts = allowedHosts
      )

    def settings(
      idleTimeout: FiniteDuration,
      maxOutgoingFrames: Int = 1024,
      allowedHosts: Vector[String] = Vector(Host)
    ): WebSocketServer.Settings =
      WebSocketServer.Settings(
        host = Host,
        allowedHosts = allowedHosts,
        port = 0,
        idleTimeout = idleTimeout,
        resources = "owe/files",
        maxOutgoingFrames = maxOutgoingFrames
      )
  }

  final class Client(val socket: WebSocket, received: Client.Received) {
    def texts: LinkedBlockingQueue[String] = received.texts

    def closed: CompletableFuture[Int] = received.closed

    def send(message: ClientMessage): Unit = socket.sendText(SessionCodec.toJson(message), true).get(10L, TimeUnit.SECONDS): Unit

    def messages(): Vector[ServerMessage] =
      Iterator.continually(received.texts.poll()).takeWhile(_ != null).map(SessionCodec.serverFromJson(_).get).toVector
  }

  object Client {
    final class Received(reading: Boolean) extends WebSocket.Listener {
      val texts: LinkedBlockingQueue[String] = LinkedBlockingQueue()
      val closed: CompletableFuture[Int] = CompletableFuture()
      private val partial: StringBuilder = StringBuilder()

      override def onText(socket: WebSocket, data: CharSequence, last: Boolean): CompletionStage[?] = {
        partial.append(data)
        if (last) {
          texts.add(partial.result()): Unit
          partial.clear()
        }
        if (reading) socket.request(1L)
        null
      }

      override def onClose(socket: WebSocket, statusCode: Int, reason: String): CompletionStage[?] = {
        closed.complete(statusCode): Unit
        null
      }
    }
  }
}
