package io.github.sndnv.owe.api.movement

import com.typesafe.config.Config
import io.github.sndnv.owe.api.config.ConfigNumbers

final case class Movement(
  profile: String,
  speed: Int,
  stepWakes: Boolean = false,
  occupancy: Option[Movement.Occupancy] = None
) {
  require(profile.nonEmpty, "Movement profiles must not be empty")
  require(speed > 0, s"Movement speed must be positive but [$speed] provided")
}

object Movement {
  val Straight: Int = 256
  val Diagonal: Int = 362

  final case class Occupancy(blockedLimit: Int) {
    require(blockedLimit >= 1, s"Occupancy blocked limits must be positive but [$blockedLimit] provided")
  }

  object Occupancy {
    def apply(config: Config): Occupancy =
      Occupancy(blockedLimit = ConfigNumbers.int(config, "blocked-limit"))
  }

  def apply(config: Config): Movement =
    Movement(
      profile = config.getString("profile"),
      speed = ConfigNumbers.int(config, "speed"),
      stepWakes = config.hasPath("step-wakes") && config.getBoolean("step-wakes"),
      occupancy = Option.when(config.hasPath("occupancy"))(Occupancy(config.getConfig("occupancy")))
    )
}
