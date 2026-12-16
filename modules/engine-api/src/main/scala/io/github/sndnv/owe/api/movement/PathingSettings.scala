package io.github.sndnv.owe.api.movement

import com.typesafe.config.Config
import io.github.sndnv.owe.api.config.ConfigNumbers

final case class PathingSettings(budget: Int) {
  require(budget >= 0, s"Pathing budget must not be negative but [$budget] provided")
}

object PathingSettings {
  val Disabled: PathingSettings = PathingSettings(budget = 0)

  def apply(config: Config): PathingSettings =
    PathingSettings(budget = ConfigNumbers.int(config, "budget"))
}
