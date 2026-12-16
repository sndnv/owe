package io.github.sndnv.owe.bench

import io.github.sndnv.owe.api.core.SpaceId
import io.github.sndnv.owe.api.input.CoreAction
import io.github.sndnv.owe.api.input.Outcome
import io.github.sndnv.owe.api.input.PlayerId
import io.github.sndnv.owe.api.input.Routing
import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.api.map.TileRectangle
import io.github.sndnv.owe.api.placement.ProbeResult
import io.github.sndnv.owe.game.testbed.town.TownModule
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
@Fork(value = 1, jvmArgsAppend = Array("-Xms4g", "-Xmx4g"))
class TownBenchmark {
  @Param(Array("1", "10", "50"))
  var scale: Int = 0

  private val space: SpaceId = SpaceId(0)
  private val player: PlayerId = PlayerId(0)
  private val stages: StageTimes = StageTimes()
  private var module: TownModule = uninitialized
  private var simulation: Simulation = uninitialized
  private var area: CoreAction = uninitialized
  private var line: CoreAction = uninitialized
  private var demolition: CoreAction = uninitialized

  @Setup(Level.Trial)
  def setup(): Unit = {
    module = TownBenchmarkScale.module()
    val types = module.types
    val blocks = TownBenchmarkScale.blocksPerSide(scale)
    val band = TownBenchmarkScale.band(blocks)
    val middle = (blocks / 2) * TownBenchmarkScale.BlockSize
    val map = TownBenchmarkScale.map(types = types, blocks = blocks)
    val start = System.nanoTime()
    simulation = Simulation.create(
      module = module,
      seed = 42L,
      spaces = Seq(space),
      settings = SimulationSettings(partitions = 1, wheelSize = 256, initialCapacity = 1024),
      maps = SortedMap(space -> map)
    )
    println(
      s"\n  map [${map.size.width} x ${map.size.height}] with [${map.structures.size}] structures created in [${(System.nanoTime() - start) / 1000000L}] ms: ${counts()}"
    )
    (0 until 500).foreach(_ => simulation.step())
    println(s"  after warm-up: ${counts()}")
    area = CoreAction.PlaceArea(
      entityType = types.Home.name,
      area = TileRectangle(
        origin = TileCoordinate(x = 0, y = band),
        width = TownBenchmarkScale.BlockSize,
        height = TownBenchmarkScale.BlockSize
      )
    )
    line = CoreAction.PlaceLine(
      entityType = types.Road.name,
      from = TileCoordinate(x = 0, y = band + 8),
      to = TileCoordinate(x = 8 * TownBenchmarkScale.BlockSize - 1, y = band + 8),
      routing = Routing.Straight
    )
    demolition = CoreAction.Demolish(
      area = TileRectangle(
        origin = TileCoordinate(x = middle, y = middle),
        width = TownBenchmarkScale.BlockSize,
        height = TownBenchmarkScale.BlockSize
      )
    )
    println(
      s"  probes: area [${describe(probeArea())}], line [${describe(probeLine())}], demolition [${describe(probeDemolition())}]"
    )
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
  def probeArea(): ProbeResult = simulation.probe(space = space, player = player, action = area)

  @Benchmark
  def probeLine(): ProbeResult = simulation.probe(space = space, player = player, action = line)

  @Benchmark
  def probeDemolition(): ProbeResult = simulation.probe(space = space, player = player, action = demolition)

  @TearDown(Level.Trial)
  def report(): Unit = {
    println(s"\n  scale [$scale] at tick [${simulation.tick.value}]: ${counts()}")
    if (!stages.isEmpty) println(stages.report())
  }

  private def describe(result: ProbeResult): String =
    result.outcome match {
      case Outcome.Partial(skipped) => s"Partial with [${skipped.size}] skipped"
      case other                    => other.toString
    }

  private def counts(): String = {
    val types = module.types
    simulation.inspect(space) { view =>
      val variants = Array.fill(3)(0)
      view.foreach(types.Home)(home => variants(view.placementOf(home).variant) += 1)
      s"roads [${view.count(types.Road)}], homes [${variants.mkString(" / ")}], markets [${view.count(types.Market)}], " +
        s"farms [${view.count(types.Farm)}], shrines [${view.count(types.Shrine)}], statues [${view.count(types.Statue)}], " +
        s"walkers [${view.count(types.Walker)}]"
    }
  }
}
