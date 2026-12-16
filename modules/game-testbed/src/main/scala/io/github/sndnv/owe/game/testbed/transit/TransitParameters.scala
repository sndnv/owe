package io.github.sndnv.owe.game.testbed.transit

import com.typesafe.config.Config
import io.github.sndnv.owe.api.config.ConfigNumbers
import io.github.sndnv.owe.api.map.MapSize
import io.github.sndnv.owe.api.movement.CostProfile
import io.github.sndnv.owe.api.movement.Movement
import io.github.sndnv.owe.api.movement.PathingSettings
import io.github.sndnv.owe.api.movement.Roaming
import io.github.sndnv.owe.api.movement.Transition
import io.github.sndnv.owe.api.placement.Placement

final case class TransitParameters(
  pathing: PathingSettings,
  profiles: Vector[CostProfile],
  transitions: Vector[Transition],
  attachment: Placement.Attachment,
  roaming: Roaming,
  priest: TransitParameters.Walker,
  buyer: TransitParameters.Walker,
  cart: TransitParameters.Walker,
  guard: TransitParameters.Walker,
  reveler: TransitParameters.Walker,
  serviceRange: Int,
  serviceWindow: Long,
  homeInterval: Long,
  templeInterval: Long,
  workshopInterval: Long,
  buyerMaxCost: Long,
  storageReach: Int,
  watchCadence: Long,
  watchShift: Long,
  watchSize: Int,
  watchReach: Int,
  festivalCadence: Long,
  festivalOffset: Long,
  festivalSize: Int,
  festivalRange: Int,
  censusCadence: Long
) {
  require(
    Seq(storageReach, watchReach, festivalRange).forall(reach => reach >= 0 && reach <= MapSize.MaxDimension),
    s"Transit reaches must be in [0, ${MapSize.MaxDimension}] but [$storageReach], [$watchReach] and [$festivalRange] provided"
  )
}

object TransitParameters {
  final case class Walker(movement: Movement, priority: Int)

  object Walker {
    def apply(config: Config): Walker =
      Walker(movement = Movement(config.getConfig("movement")), priority = ConfigNumbers.int(config, "priority"))
  }

  def apply(config: Config): TransitParameters =
    TransitParameters(
      pathing = PathingSettings(config.getConfig("pathing")),
      profiles = CostProfile.all(config, "profiles"),
      transitions = Transition.all(config, "transitions"),
      attachment = Placement.Attachment(config.getConfig("attachment")),
      roaming = Roaming(config.getConfig("roaming")),
      priest = Walker(config.getConfig("priest")),
      buyer = Walker(config.getConfig("buyer")),
      cart = Walker(config.getConfig("cart")),
      guard = Walker(config.getConfig("guard")),
      reveler = Walker(config.getConfig("reveler")),
      serviceRange = ConfigNumbers.int(config, "service-range"),
      serviceWindow = ConfigNumbers.long(config, "service-window"),
      homeInterval = ConfigNumbers.long(config, "home-interval"),
      templeInterval = ConfigNumbers.long(config, "temple-interval"),
      workshopInterval = ConfigNumbers.long(config, "workshop-interval"),
      buyerMaxCost = ConfigNumbers.long(config, "buyer-max-cost"),
      storageReach = ConfigNumbers.int(config, "storage-reach"),
      watchCadence = ConfigNumbers.long(config, "watch-cadence"),
      watchShift = ConfigNumbers.long(config, "watch-shift"),
      watchSize = ConfigNumbers.int(config, "watch-size"),
      watchReach = ConfigNumbers.int(config, "watch-reach"),
      festivalCadence = ConfigNumbers.long(config, "festival-cadence"),
      festivalOffset = ConfigNumbers.long(config, "festival-offset"),
      festivalSize = ConfigNumbers.int(config, "festival-size"),
      festivalRange = ConfigNumbers.int(config, "festival-range"),
      censusCadence = ConfigNumbers.long(config, "census-cadence")
    )
}
