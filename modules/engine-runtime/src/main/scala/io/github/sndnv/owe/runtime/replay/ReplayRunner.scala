package io.github.sndnv.owe.runtime.replay

import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.module.GameModule
import io.github.sndnv.owe.protocol.replay.Replay
import io.github.sndnv.owe.runtime.save.LoadedSave
import io.github.sndnv.owe.runtime.save.SaveFormat
import io.github.sndnv.owe.runtime.verification.Checksums
import io.github.sndnv.owe.runtime.verification.Divergence
import io.github.sndnv.owe.runtime.verification.HeavyMode
import io.github.sndnv.owe.simulation.Simulation
import io.github.sndnv.owe.simulation.SimulationSettings

import scala.collection.immutable.SortedSet
import scala.collection.mutable

object ReplayRunner {
  def run(
    replay: Replay,
    format: SaveFormat,
    module: () => GameModule,
    settings: SimulationSettings,
    heavyInterval: Option[Long] = None
  ): Option[Divergence] = {
    val loaded = format.read(bytes = replay.getInitial.toByteArray, module = module(), settings = settings)
    require(
      !loaded.behaviorChanged,
      s"The replay was recorded under other behavior and must be re-recorded: ${differences(loaded, format)}"
    )
    val start = loaded.simulation.tick.value
    val ticks = replay.batches.map(_.tick)
    require(replay.end >= start, s"The replay ends at tick [${replay.end}] before it starts at tick [$start]")
    require(ticks.forall(tick => tick >= start && tick < replay.end), s"Input batches must be within [$start, ${replay.end})")
    require(ticks == ticks.sorted, "Input batches must be in tick order")

    val expected = replay.checksums.map(ReplayRecords.toChecksums(replay.subsystems, _))
    require(
      expected.lastOption.exists(_.tick.value == replay.end),
      s"The replay must have a checksum record at its end tick [${replay.end}]"
    )
    val checkpoints = SortedSet.from(expected.map(_.tick.value))
    val batches = replay.batches.groupBy(_.tick)
    val heavy =
      heavyInterval.map(interval => HeavyMode(format = format, module = module, settings = settings, interval = interval))
    val actual = mutable.ArrayBuffer.empty[Checksums]
    var simulation = loaded.simulation

    if (checkpoints.contains(start)) actual += Checksums.of(simulation)
    (start until replay.end).foreach { tick =>
      batches.getOrElse(tick, Seq.empty).foreach { batch =>
        simulation.submit(batch.inputs.map(ReplayRecords.toAction(Tick(tick), _))): Unit
      }
      simulation.step()
      simulation = heavy.fold(simulation)(_.check(simulation))
      if (checkpoints.contains(tick + 1L)) actual += Checksums.of(simulation)
    }

    Divergence.find(expected, actual.toVector)
  }

  private def differences(loaded: LoadedSave, format: SaveFormat): String = {
    val header = loaded.header
    val moduleBehavior = loaded.simulation.module.behaviorVersion
    Vector(
      Option.when(header.engineBehavior != Simulation.BehaviorVersion)(
        s"engine behavior [${header.engineBehavior}] is now [${Simulation.BehaviorVersion}]"
      ),
      Option.when(header.moduleBehavior != moduleBehavior)(
        s"module behavior [${header.moduleBehavior}] is now [$moduleBehavior]"
      ),
      Option.when(header.configHash != format.configHash)("config hash differs")
    ).flatten.mkString(", ")
  }
}
