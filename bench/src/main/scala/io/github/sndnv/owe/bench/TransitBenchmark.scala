package io.github.sndnv.owe.bench

import io.github.sndnv.owe.api.core.SpaceId
import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.input.CoreAction
import io.github.sndnv.owe.api.input.InputAction
import io.github.sndnv.owe.api.input.Outcome
import io.github.sndnv.owe.api.input.Payload
import io.github.sndnv.owe.api.input.PlayerId
import io.github.sndnv.owe.api.input.Routing
import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.api.map.TileRectangle
import io.github.sndnv.owe.api.placement.ProbeResult
import io.github.sndnv.owe.game.testbed.transit.TransitLayout
import io.github.sndnv.owe.game.testbed.transit.TransitModule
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
import org.openjdk.jmh.annotations.TearDown
import org.openjdk.jmh.annotations.Warmup
import org.openjdk.jmh.infra.BenchmarkParams
import org.openjdk.jmh.infra.IterationParams
import org.openjdk.jmh.runner.IterationType

import java.util.concurrent.TimeUnit
import scala.collection.immutable.SortedMap
import scala.compiletime.uninitialized

@State(Scope.Benchmark)
@BenchmarkMode(Array(Mode.AverageTime))
@OutputTimeUnit(TimeUnit.MILLISECONDS)
@Warmup(iterations = 3, time = 5)
@Measurement(iterations = 5, time = 5)
@Fork(value = 1, jvmArgsAppend = Array("-Xms4g", "-Xmx16g"))
class TransitBenchmark {
  @Param(Array("1", "10", "50"))
  var scale: Int = 0

  private val space: SpaceId = SpaceId(0)
  private val player: PlayerId = PlayerId(0)
  private val stages: StageTimes = StageTimes()
  private var module: TransitModule = uninitialized
  private var simulation: Simulation = uninitialized
  private var route: CoreAction = uninitialized
  private var demolition: CoreAction = uninitialized
  private var restoration: CoreAction = uninitialized
  private var sequence: Long = 0L

  @Setup(Level.Trial)
  def setup(benchmark: BenchmarkParams): Unit = {
    val layout = TransitBenchmarkScale.layout(scale)
    module = TransitModule(TransitBenchmarkScale.parameters(layout))
    val types = module.types
    val map = TransitBenchmarkScale.map(layout)
    val start = System.nanoTime()
    simulation = Simulation.create(
      module = module,
      seed = 42L,
      spaces = Seq(space),
      settings = SimulationSettings(partitions = 1, wheelSize = 256, initialCapacity = 1024),
      maps = SortedMap(space -> map)
    )
    println(
      s"\n  map [${map.size.width} x ${map.size.height}] of [${layout.columns} x ${layout.rows}] districts with " +
        s"[${map.structures.size}] structures created in [${(System.nanoTime() - start) / 1000000L}] ms"
    )
    val warming = System.nanoTime()
    (0 until 300).foreach(_ => simulation.step())
    println(s"  warmed up for [300] ticks in [${(System.nanoTime() - warming) / 1000000L}] ms: ${counts()}")
    System.gc()
    val runtime = Runtime.getRuntime
    println(s"  heap used after warm-up [${(runtime.totalMemory() - runtime.freeMemory()) / (1024L * 1024L)}] MB")
    if (benchmark.getBenchmark.endsWith(".step") || benchmark.getBenchmark.endsWith(".stepAfterEdit")) {
      val latency = PathingLatency(Seq(types.Priest, types.Buyer, types.Cart, types.Guard, types.Reveler))
      latency.start(simulation = simulation, space = space)
      (0 until 200).foreach { _ =>
        simulation.step(latency)
        latency.observe(simulation = simulation, space = space)
      }
      println(latency.report())
      println(s"  after the pathing observation: ${counts()}")
    }
    val middle = TileCoordinate(
      x = (layout.columns / 2) * TransitLayout.Width + 10,
      y = (layout.rows / 2) * TransitLayout.Height + 8
    )
    demolition = CoreAction.Demolish(TileRectangle(origin = middle, width = 1, height = 1))
    restoration = CoreAction.Place(entityType = types.Road.name, origin = middle, orientation = None)
    route = CoreAction.PlaceLine(
      entityType = types.Road.name,
      from = TileCoordinate(x = 1, y = 12),
      to = TileCoordinate(x = map.size.width - 4, y = map.size.height - 2),
      routing = Routing.Pathfind
    )
    if (benchmark.getBenchmark.endsWith(".probePathfind")) println(s"  probes: pathfind [${describe(probePathfind())}]")
    if (benchmark.getBenchmark.endsWith(".edit") || benchmark.getBenchmark.endsWith(".stepAfterEdit")) {
      println(s"  probes: edit [${edit().mkString(", ")}]")
    }
  }

  @TearDown(Level.Iteration)
  def resetAfterWarmUp(iteration: IterationParams): Unit =
    if (iteration.getType == IterationType.WARMUP) stages.reset()

  @Benchmark
  def step(): Unit = {
    simulation.step(stages)
    stages.ticked()
  }

  @Benchmark
  @BenchmarkMode(Array(Mode.SingleShotTime))
  @Warmup(iterations = 0)
  @Measurement(iterations = 20)
  def stepAfterEdit(): Unit =
    step()

  @Benchmark
  def edit(): Seq[Outcome] = {
    sequence += 2L
    simulation
      .submit(
        Seq(input(sequence = sequence, action = demolition), input(sequence = sequence + 1L, action = restoration))
      )
      .map(_.outcome)
  }

  @Benchmark
  def probePathfind(): ProbeResult = simulation.probe(space = space, player = player, action = route)

  @TearDown(Level.Trial)
  def report(): Unit = {
    println(s"\n  scale [$scale] at tick [${simulation.tick.value}]: ${counts()}")
    if (!stages.isEmpty) println(stages.report())
  }

  private def input(sequence: Long, action: CoreAction): InputAction =
    InputAction(
      tick = Tick(simulation.tick.value),
      player = player,
      sequence = sequence,
      space = space,
      payload = Payload.Core(action)
    )

  private def describe(result: ProbeResult): String =
    result.outcome match {
      case Outcome.Partial(skipped) => s"Partial with [${skipped.size}] skipped"
      case other                    => other.toString
    }

  private def counts(): String = {
    val types = module.types
    simulation.inspect(space) { view =>
      val buildings = Seq(types.Home, types.Storage, types.Workshop, types.Temple).map(view.count).sum
      val structures =
        Seq(types.Road, types.Ramp, types.Gatehouse, types.Garden, types.Wall, types.Stairs, types.Dock, types.Monument)
          .map(view.count)
          .sum
      val walkers =
        Seq(types.Priest, types.Buyer, types.Cart, types.Guard, types.Reveler).map(walker => walker -> view.count(walker))
      s"buildings [$buildings], other structures [$structures], walkers [${walkers.map(_._2).sum}] (" +
        walkers.map((walker, count) => s"${walker.name.stripPrefix("testbed-transit.")} $count").mkString(", ") + ")"
    }
  }
}
