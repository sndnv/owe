package io.github.sndnv.owe.api.placement

import com.typesafe.config.Config
import io.github.sndnv.owe.api.config.ConfigNumbers

final case class UndoSettings(window: Long, depth: Int) {
  require(window >= 0L, s"Undo window must not be negative but [$window] provided")
  require(depth >= 0, s"Undo depth must not be negative but [$depth] provided")
}

object UndoSettings {
  val Disabled: UndoSettings = UndoSettings(window = 0L, depth = 0)

  def apply(config: Config): UndoSettings =
    UndoSettings(window = ConfigNumbers.long(config, "window"), depth = ConfigNumbers.int(config, "depth"))
}
