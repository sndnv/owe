package io.github.sndnv.owe.runtime.replay

import com.google.protobuf.ByteString
import io.github.sndnv.owe.protocol.replay.ChecksumRecord
import io.github.sndnv.owe.protocol.replay.InputBatch
import io.github.sndnv.owe.protocol.replay.Replay
import io.github.sndnv.owe.protocol.save.Save
import io.github.sndnv.owe.protocol.save.SaveHeader
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class GoldenReplayRecorderSpec extends AnyFlatSpec with Matchers {
  "A golden replay recorder" should "write new goldens" in {
    select(("new", replay(), None)) shouldBe Seq("new")
  }

  it should "keep goldens whose content and behavior are unchanged, even if their initial save has an older schema" in {
    select(
      ("same", replay(), Some(replay())),
      ("older", replay(engineSchema = 2, moduleSchema = 2), Some(replay(engineSchema = 1, moduleSchema = 1)))
    ) shouldBe empty
  }

  it should "refuse content changes without a behavior or config change unless forced" in {
    val stored = replay()
    val changed = Seq(
      ("end", stored.copy(end = 11L), Some(stored)),
      ("batches", stored.copy(batches = Seq(InputBatch(tick = 2L))), Some(stored)),
      ("subsystems", stored.copy(subsystems = Seq("space/0")), Some(stored)),
      ("checksums", stored.copy(checksums = Seq(ChecksumRecord(tick = 2L))), Some(stored)),
      ("older", replay(engineSchema = 2, moduleSchema = 2).copy(end = 11L), Some(replay(engineSchema = 1, moduleSchema = 1)))
    )

    changed.foreach(recording => an[IllegalArgumentException] should be thrownBy select(recording))
    an[IllegalArgumentException] should be thrownBy select(("new", replay(), None), changed.head)
    GoldenReplayRecorder.select(recordings = changed, force = true) shouldBe changed.map(_._1)
  }

  it should "re-record goldens whose behavior or config changed, with or without content changes" in {
    select(
      ("engine", replay(engineBehavior = 2), Some(replay(engineBehavior = 1))),
      ("module", replay(moduleBehavior = 2), Some(replay(moduleBehavior = 1))),
      ("config", replay(configHash = "b"), Some(replay(configHash = "a"))),
      ("content", replay(configHash = "b").copy(end = 11L), Some(replay(configHash = "a")))
    ) shouldBe Seq("engine", "module", "config", "content")
  }

  private def select(recordings: (String, Replay, Option[Replay])*): Seq[String] =
    GoldenReplayRecorder.select(recordings = recordings, force = false)

  private def replay(
    engineSchema: Int = 2,
    engineBehavior: Int = 1,
    moduleSchema: Int = 1,
    moduleBehavior: Int = 1,
    configHash: String = ""
  ): Replay =
    Replay(
      initial = Some(
        Save(header =
          Some(
            SaveHeader(
              engineSchema = engineSchema,
              engineBehavior = engineBehavior,
              module = "golden",
              moduleSchema = moduleSchema,
              moduleBehavior = moduleBehavior,
              configHash = ByteString.copyFromUtf8(configHash)
            )
          )
        )
      ),
      end = 10L
    )
}
