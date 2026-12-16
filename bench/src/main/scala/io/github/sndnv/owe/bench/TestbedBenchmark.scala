package io.github.sndnv.owe.bench

import io.github.sndnv.owe.api.core.SpaceId
import io.github.sndnv.owe.game.testbed.TestbedModule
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
import scala.compiletime.uninitialized

@State(Scope.Benchmark)
@BenchmarkMode(Array(Mode.AverageTime))
@OutputTimeUnit(TimeUnit.MILLISECONDS)
@Warmup(iterations = 3, time = 5)
@Measurement(iterations = 5, time = 5)
@Fork(value = 1, jvmArgsAppend = Array("-Xms4g", "-Xmx4g"))
class TestbedBenchmark {
  @Param(Array("1", "10", "50"))
  var scale: Int = 0

  private val space: SpaceId = SpaceId(0)
  private val stages: StageTimes = StageTimes()
  private var module: TestbedModule = uninitialized
  private var simulation: Simulation = uninitialized

  @Setup(Level.Trial)
  def setup(): Unit = {
    module = BenchmarkScale.module(scale)
    simulation = Simulation.create(
      module = module,
      seed = 42L,
      spaces = Seq(space),
      settings = SimulationSettings(partitions = 1, wheelSize = 256, initialCapacity = 1024)
    )
    (0 until 500).foreach(_ => simulation.step())
    println(s"\n  after warm-up: ${counts()}")
  }

  @TearDown(Level.Iteration)
  def resetAfterWarmUp(iteration: IterationParams): Unit =
    if (iteration.getType == IterationType.WARMUP) stages.reset()

  @Benchmark
  def step(): Unit = {
    simulation.step(stages)
    stages.ticked()
  }

  @TearDown(Level.Trial)
  def report(): Unit = {
    println(s"\n  scale [$scale] at tick [${simulation.tick.value}]: ${counts()}")
    println(stages.report())
  }

  private def counts(): String = {
    val types = module.types
    simulation.inspect(space) { view =>
      import types.Carrier
      import types.Farm
      import types.Field
      import types.Home
      import types.Market
      import types.Peddler
      val buildings = Seq(Market, Home, Farm).map(view.count).sum
      val walkers = Seq(Carrier, Peddler).map(view.count).sum
      s"buildings [$buildings], walkers [$walkers] (carriers [${view.count(Carrier)}], peddlers [${view.count(Peddler)}]), " +
        s"fields [${view.count(Field)}]"
    }
  }
}
