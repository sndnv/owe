package io.github.sndnv.owe.runtime.replay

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
      val recorded = Goldens.record(golden)
      val stored = Option.when(Files.exists(file))(Replay.parseFrom(Files.readAllBytes(file)))
      println(
        stored
          .fold(s"${golden.name}: new golden with [${recorded.checksums.size}] checkpoints")(describe(golden.name, _, recorded))
      )
      (golden.name, file, recorded, stored)
    }
    val unversioned = recordings.collect {
      case (name, _, recorded, Some(stored)) if stored != recorded && versions(stored) == versions(recorded) => name
    }
    require(
      force || unversioned.isEmpty,
      s"Goldens [${unversioned.mkString(", ")}] changed without an engine or module version change; nothing was written"
    )
    recordings.foreach((_, file, recorded, _) => Files.write(file, recorded.toByteArray))
  }

  private def versions(replay: Replay): (Int, Int, Int, Int) = {
    val header = replay.getInitial.getHeader
    (header.engineSchema, header.engineBehavior, header.moduleSchema, header.moduleBehavior)
  }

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
    val notes = Seq(
      Option.when(stored.initial != recorded.initial)("  initial save changed"),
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
