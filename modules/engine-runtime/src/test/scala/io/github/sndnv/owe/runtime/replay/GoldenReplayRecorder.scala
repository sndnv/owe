package io.github.sndnv.owe.runtime.replay

import com.google.protobuf.ByteString
import io.github.sndnv.owe.protocol.replay.Replay

import java.nio.file.Files
import java.nio.file.Path

object GoldenReplayRecorder {
  def main(args: Array[String]): Unit = {
    val (flags, paths) = args.toVector.partition(_.startsWith("-"))
    require(
      flags.forall(_ == "--force") && paths.size <= 1,
      s"Usage: GoldenReplayRecorder [directory] [--force] but [${args.mkString(" ")}] provided; nothing was written"
    )
    val force = flags.nonEmpty
    val directory = Path.of(paths.headOption.getOrElse("modules/engine-runtime/src/test/resources/replays"))
    Files.createDirectories(directory)
    val recordings = Goldens.all.map { golden =>
      val file = directory.resolve(s"${golden.name}.replay")
      val recorded = golden.record()
      val stored = Option.when(Files.exists(file))(Replay.parseFrom(Files.readAllBytes(file)))
      println(
        stored
          .fold(s"${golden.name}: new golden with [${recorded.checksums.size}] checkpoints")(previous =>
            describe(name = golden.name, stored = previous, recorded = recorded)
          )
      )
      (golden.name, file, recorded, stored)
    }
    val selected = select(recordings = recordings.map((name, _, recorded, stored) => (name, recorded, stored)), force = force)
    recordings
      .filter((name, _, _, _) => selected.contains(name))
      .foreach((_, file, recorded, _) => Files.write(file, recorded.toByteArray))
  }

  private[replay] def select(recordings: Seq[(String, Replay, Option[Replay])], force: Boolean): Seq[String] = {
    val changed = recordings.filter((_, recorded, stored) => stored.forall(changes(_, recorded)))
    val unversioned = changed.collect {
      case (name, recorded, Some(stored)) if behaviorOf(stored) == behaviorOf(recorded) => name
    }
    require(
      force || unversioned.isEmpty,
      s"Goldens [${unversioned.mkString(", ")}] changed without an engine behavior, module behavior or config change; nothing was written"
    )
    changed.map((name, _, _) => name)
  }

  private[replay] def behaviorOf(replay: Replay): (Int, Int, ByteString) = {
    val header = replay.getInitial.getHeader
    (header.engineBehavior, header.moduleBehavior, header.configHash)
  }

  private def changes(stored: Replay, recorded: Replay): Boolean =
    stored.batches != recorded.batches || stored.checksums != recorded.checksums ||
      stored.subsystems != recorded.subsystems || stored.end != recorded.end ||
      behaviorOf(stored) != behaviorOf(recorded)

  private def describe(name: String, stored: Replay, recorded: Replay): String = {
    val storedChecksums = checksums(stored)
    val recordedChecksums = checksums(recorded)
    val ticks = storedChecksums.keySet ++ recordedChecksums.keySet
    val differences = ticks.toVector.sorted.flatMap { tick =>
      val storedAtTick = storedChecksums.getOrElse(tick, Map.empty[String, Long])
      val recordedAtTick = recordedChecksums.getOrElse(tick, Map.empty[String, Long])
      (storedAtTick.keySet ++ recordedAtTick.keySet).toVector.sorted
        .filter(subsystem => storedAtTick.get(subsystem) != recordedAtTick.get(subsystem))
        .map { subsystem =>
          s"  tick [$tick] [$subsystem]: [${storedAtTick.get(subsystem).fold("-")(_.toString)}] -> [${recordedAtTick.get(subsystem).fold("-")(_.toString)}]"
        }
    }
    val changedTicks = ticks.count(tick => storedChecksums.get(tick) != recordedChecksums.get(tick))
    val (storedEngine, storedModule, storedHash) = behaviorOf(stored)
    val (recordedEngine, recordedModule, recordedHash) = behaviorOf(recorded)
    val notes = Seq(
      Option.when(storedEngine != recordedEngine)(s"  engine behavior changed: [$storedEngine] -> [$recordedEngine]"),
      Option.when(storedModule != recordedModule)(s"  module behavior changed: [$storedModule] -> [$recordedModule]"),
      Option.when(storedHash != recordedHash)("  config hash changed"),
      Option.when(stored.initial != recorded.initial) {
        val storedSchema = stored.getInitial.getHeader.engineSchema
        val recordedSchema = recorded.getInitial.getHeader.engineSchema
        if (storedSchema != recordedSchema) s"  initial save schema: [$storedSchema] -> [$recordedSchema]"
        else "  initial save changed"
      },
      Option.when(stored.batches != recorded.batches)("  inputs changed"),
      Option.when(stored.end != recorded.end)(s"  end changed: [${stored.end}] -> [${recorded.end}]")
    ).flatten
    val summary =
      s"$name: [${differences.size}] checksum differences in [$changedTicks] of [${recordedChecksums.size}] checkpoints"
    (summary +: (notes ++ differences.take(20))).mkString("\n")
  }

  private def checksums(replay: Replay): Map[Long, Map[String, Long]] =
    replay.checksums.map(record => record.tick -> ReplayRecords.toChecksums(replay.subsystems, record).subsystems.toMap).toMap
}
