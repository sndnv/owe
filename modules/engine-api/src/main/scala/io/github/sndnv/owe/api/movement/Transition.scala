package io.github.sndnv.owe.api.movement

import com.typesafe.config.Config
import io.github.sndnv.owe.api.config.ConfigNumbers

import scala.jdk.CollectionConverters.*

final case class Transition(name: String, from: String, to: String, cost: Int) {
  require(name.nonEmpty, "Transition names must not be empty")
  require(from != to, s"Transition [$name] must connect two different layers but [$from] provided twice")
  require(
    cost >= 0 && cost <= Transition.MaxCost,
    s"Cost of transition [$name] must be in [0, ${Transition.MaxCost}] but [$cost] provided"
  )
}

object Transition {
  val MaxCost: Int = 1 << 24

  def apply(config: Config): Transition =
    Transition(
      name = config.getString("name"),
      from = config.getString("from"),
      to = config.getString("to"),
      cost = ConfigNumbers.int(config, "cost")
    )

  def all(config: Config, path: String): Vector[Transition] =
    config.getConfigList(path).asScala.toVector.map(Transition(_))
}
