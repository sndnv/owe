package io.github.sndnv.owe.game.testbed.town

import com.typesafe.config.Config
import io.github.sndnv.owe.api.config.ConfigNumbers
import io.github.sndnv.owe.api.decay.Decay
import io.github.sndnv.owe.api.effect.AreaEffect
import io.github.sndnv.owe.api.placement.Condition
import io.github.sndnv.owe.api.placement.Placement
import io.github.sndnv.owe.api.placement.UndoSettings

final case class TownParameters(
  appealRange: Int,
  growThreshold: Int,
  homeCapacity: Int,
  homeInterval: Long,
  harvestInterval: Long,
  dispatchCadence: Long,
  dispatchOffset: Long,
  walkerSteps: Int,
  walkerStep: Long,
  visitDecay: Decay,
  visitCap: Int,
  surveyCadence: Long,
  homeConditions: Condition,
  farmConditions: Condition,
  roadPartial: Placement.Partial,
  shrineDemolition: Placement.Demolition,
  homeEffects: Vector[AreaEffect.Contribution],
  marketEffects: Vector[AreaEffect.Contribution],
  statueEffects: Vector[AreaEffect.Contribution],
  undo: UndoSettings
)

object TownParameters {
  def apply(config: Config): TownParameters =
    TownParameters(
      appealRange = ConfigNumbers.int(config, "appeal-range"),
      growThreshold = ConfigNumbers.int(config, "grow-threshold"),
      homeCapacity = ConfigNumbers.int(config, "home-capacity"),
      homeInterval = ConfigNumbers.long(config, "home-interval"),
      harvestInterval = ConfigNumbers.long(config, "harvest-interval"),
      dispatchCadence = ConfigNumbers.long(config, "dispatch-cadence"),
      dispatchOffset = ConfigNumbers.long(config, "dispatch-offset"),
      walkerSteps = ConfigNumbers.int(config, "walker-steps"),
      walkerStep = ConfigNumbers.long(config, "walker-step"),
      visitDecay = Decay(config.getConfig("visit-decay")),
      visitCap = ConfigNumbers.int(config, "visit-cap"),
      surveyCadence = ConfigNumbers.long(config, "survey-cadence"),
      homeConditions = Condition.all(config, "home-conditions"),
      farmConditions = Condition.all(config, "farm-conditions"),
      roadPartial = Placement.Partial(config.getConfig("road")),
      shrineDemolition = Placement.Demolition(config.getConfig("shrine")),
      homeEffects = AreaEffect.Contribution.all(config, "home-effects"),
      marketEffects = AreaEffect.Contribution.all(config, "market-effects"),
      statueEffects = AreaEffect.Contribution.all(config, "statue-effects"),
      undo = UndoSettings(config.getConfig("undo"))
    )
}
