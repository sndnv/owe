package io.github.sndnv.owe.bench

import io.github.sndnv.owe.api.core.SpaceId
import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.input.InputAction
import io.github.sndnv.owe.api.map.MapSize
import io.github.sndnv.owe.game.testbed.transit.TransitModule
import io.github.sndnv.owe.protocol.session.Ack
import io.github.sndnv.owe.protocol.session.ClientMessage
import io.github.sndnv.owe.protocol.session.DetailKind
import io.github.sndnv.owe.protocol.session.Hello
import io.github.sndnv.owe.protocol.session.Rectangle
import io.github.sndnv.owe.protocol.session.ServerMessage
import io.github.sndnv.owe.protocol.session.SessionCodec
import io.github.sndnv.owe.protocol.session.Snapshot
import io.github.sndnv.owe.protocol.session.Subscribe
import io.github.sndnv.owe.runtime.loop.LoopRejection
import io.github.sndnv.owe.runtime.loop.TickLoop
import io.github.sndnv.owe.runtime.session.Link
import io.github.sndnv.owe.runtime.session.SessionHub
import io.github.sndnv.owe.runtime.text.TextFormatter
import io.github.sndnv.owe.runtime.verification.Checksums
import io.github.sndnv.owe.simulation.Simulation
import io.github.sndnv.owe.simulation.SimulationSettings
import org.openjdk.jmh.annotations.Benchmark
import org.openjdk.jmh.annotations.BenchmarkMode
import org.openjdk.jmh.annotations.Fork
import org.openjdk.jmh.annotations.Level
import org.openjdk.jmh.annotations.Measurement
import org.openjdk.jmh.annotations.Mode
import org.openjdk.jmh.annotations.OutputTimeUnit
import org.openjdk.jmh.annotations.Param
import org.openjdk.jmh.annotations.Scope
import org.openjdk.jmh.annotations.Setup
import org.openjdk.jmh.annotations.State
import org.openjdk.jmh.annotations.Warmup
import org.openjdk.jmh.infra.BenchmarkParams

import java.util.concurrent.TimeUnit
import scala.collection.immutable.SortedMap
import scala.compiletime.uninitialized
import scala.concurrent.duration.*

@State(Scope.Benchmark)
@BenchmarkMode(Array(Mode.AverageTime))
@OutputTimeUnit(TimeUnit.MILLISECONDS)
@Warmup(iterations = 3, time = 5)
@Measurement(iterations = 5, time = 5)
@Fork(value = 1, jvmArgsAppend = Array("-Xms4g", "-Xmx16g"))
class SessionBenchmark {
  @Param(Array("1", "10", "50"))
  var scale: Int = 0

  @Param(Array("tiles", "chunks"))
  var view: String = ""

  private val space: SpaceId = SpaceId(0)
  private val link: SessionBenchmark.Latest = SessionBenchmark.Latest()
  private var simulation: Simulation = uninitialized
  private var hub: SessionHub = uninitialized
  private var connection: SessionHub.Connection = uninitialized
  private var subscription: ClientMessage = uninitialized
  private var stepping: Boolean = false

  @Setup(Level.Trial)
  def setup(benchmark: BenchmarkParams): Unit = {
    val layout = TransitBenchmarkScale.layout(scale)
    val module = TransitModule(TransitBenchmarkScale.parameters(layout))
    val map = TransitBenchmarkScale.map(layout)
    simulation = Simulation.create(
      module = module,
      seed = 42L,
      spaces = Seq(space),
      settings = SimulationSettings(partitions = 1, wheelSize = 256, initialCapacity = 1024),
      maps = SortedMap(space -> map)
    )
    (0 until 300).foreach(_ => simulation.step())
    val access = SessionBenchmark.Access(simulation)
    hub = SessionHub(
      execute = task => task(access),
      formatter = TextFormatter(module = module.id, classLoader = classOf[SessionBenchmark].getClassLoader),
      settings = SessionHub.Settings(window = 8, maxRate = 30)
    )
    connection = hub.connect(link = link, capabilities = SessionHub.Capability.values.toSet)
    subscription = SessionBenchmark.subscription(view = view, size = map.size)
    connection.receive(ClientMessage(message = ClientMessage.Message.Hello(Hello(language = "en"))))
    connection.receive(subscription)
    val full = link.snapshot
    acknowledge()
    simulation.step()
    hub.stepped(simulation)
    val delta = link.snapshot
    val viewport = subscription.getSubscribe.getViewport
    println(
      s"\n  map [${map.size.width} x ${map.size.height}], view [$view]: " +
        s"[${viewport.width} x ${viewport.height}] at [${viewport.x}, ${viewport.y}]"
    )
    println(s"  full snapshot: ${SessionBenchmark.describe(full)}")
    println(s"  delta snapshot after one tick: ${SessionBenchmark.describe(delta)}")
    stepping = benchmark.getBenchmark.endsWith(".delta")
  }

  @Setup(Level.Invocation)
  def prepare(): Unit = {
    acknowledge()
    if (stepping) simulation.step()
  }

  @Benchmark
  def delta(): Snapshot = {
    hub.stepped(simulation)
    link.snapshot
  }

  @Benchmark
  def full(): Snapshot = {
    connection.receive(subscription)
    link.snapshot
  }

  private def acknowledge(): Unit =
    connection.receive(ClientMessage(message = ClientMessage.Message.Ack(Ack(tick = link.snapshot.tick))))
}

object SessionBenchmark {
  val Viewport: Int = 64

  def subscription(view: String, size: MapSize): ClientMessage = {
    val (viewport, detail) = view match {
      case "tiles" =>
        (
          Rectangle(
            x = (size.width - Viewport) / 2,
            y = (size.height - Viewport) / 2,
            width = Viewport,
            height = Viewport
          ),
          DetailKind.DETAIL_KIND_TILES
        )
      case "chunks" =>
        (Rectangle(x = 0, y = 0, width = size.width, height = size.height), DetailKind.DETAIL_KIND_CHUNKS)
      case other =>
        throw IllegalArgumentException(s"View must be [tiles] or [chunks] but [$other] provided")
    }
    ClientMessage(
      message = ClientMessage.Message.Subscribe(Subscribe(space = 0, viewport = Some(viewport), detail = detail, rate = 10))
    )
  }

  def describe(snapshot: Snapshot): String = {
    val bytes = SessionCodec.toJson(ServerMessage(message = ServerMessage.Message.Snapshot(snapshot))).length
    s"tick [${snapshot.tick}], upserts [${snapshot.upserts.size}] (mobile [${snapshot.upserts.count(_.body.isMobile)}]), " +
      s"removals [${snapshot.removals.size}], chunks [${snapshot.chunks.size}], summaries [${snapshot.summaries.size}], " +
      s"JSON [$bytes] characters"
  }

  final class Latest extends Link {
    var snapshot: Snapshot = Snapshot()

    override def send(message: ServerMessage): Unit =
      message.message match {
        case ServerMessage.Message.Snapshot(sent) => snapshot = sent
        case _                                    => ()
      }

    override def close(): Unit = ()
  }

  final class Access(override val simulation: Simulation) extends TickLoop.Access {
    override val settings: TickLoop.Settings = TickLoop.Settings(tickDuration = 100.millis, latency = 0L, maxCatchUp = 1)

    override def state: TickLoop.State =
      TickLoop.State(tick = simulation.tick, paused = true, speed = 100, checkpoints = Vector.empty)

    override def checkpoint(): Either[LoopRejection, Tick] = unsupported("checkpoint")

    override def replayFrom(tick: Tick): Either[LoopRejection, Tick] = unsupported("replayFrom")

    override def checksums(): Either[LoopRejection, Checksums] = unsupported("checksums")

    override def submit(action: InputAction): Unit = unsupported("submit")

    override def pause(): Unit = unsupported("pause")

    override def resume(): Unit = unsupported("resume")

    override def step(ticks: Int): Either[LoopRejection, Unit] = unsupported("step")

    override def speed(percent: Int): Either[LoopRejection, Unit] = unsupported("speed")

    private def unsupported(operation: String): Nothing =
      throw UnsupportedOperationException(s"The benchmark's loop access does not support [$operation]")
  }
}
