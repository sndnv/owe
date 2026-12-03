package io.github.sndnv.owe.runtime.replay

import io.github.sndnv.owe.api.input.InputAction
import io.github.sndnv.owe.api.input.InputResult
import io.github.sndnv.owe.protocol.replay.ChecksumRecord
import io.github.sndnv.owe.protocol.replay.InputBatch
import io.github.sndnv.owe.protocol.replay.Replay
import io.github.sndnv.owe.protocol.save.Save
import io.github.sndnv.owe.runtime.loop.LoopListener
import io.github.sndnv.owe.runtime.save.SaveFormat
import io.github.sndnv.owe.runtime.verification.Checksums
import io.github.sndnv.owe.simulation.Simulation

import scala.collection.mutable

final class ReplayRecorder(format: SaveFormat, simulation: Simulation, interval: Long) extends LoopListener {
  require(interval > 0L, s"Checksum interval must be positive but [$interval] provided")

  private val initial: Save = Save.parseFrom(format.write(simulation))
  private val subsystems: Vector[String] = Checksums.of(simulation).subsystems.keys.toVector
  private val batches: mutable.ArrayBuffer[InputBatch] = mutable.ArrayBuffer.empty
  private val checksums: mutable.ArrayBuffer[ChecksumRecord] = mutable.ArrayBuffer.empty

  override def submitted(inputs: Seq[InputAction], results: Seq[InputResult]): Unit =
    inputs.headOption.foreach { first =>
      batches += InputBatch(tick = first.tick.value, inputs = inputs.map(ReplayRecords.toRecord))
    }

  override def stepped(current: Simulation): Unit =
    if (current.tick.value % interval == 0L) checkpoint(current)

  def replay(current: Simulation): Replay = {
    if (!checksums.lastOption.exists(_.tick == current.tick.value)) checkpoint(current)
    Replay(
      initial = Some(initial),
      end = current.tick.value,
      batches = batches.toVector,
      subsystems = subsystems,
      checksums = checksums.toVector
    )
  }

  private def checkpoint(current: Simulation): Unit = {
    val recorded = Checksums.of(current)
    require(
      recorded.subsystems.keys.toVector == subsystems,
      s"Subsystems changed during the recording from [${subsystems.mkString(", ")}] to [${recorded.subsystems.keys.mkString(", ")}]"
    )
    checksums += ChecksumRecord(tick = recorded.tick.value, values = recorded.subsystems.values.toVector)
  }
}
