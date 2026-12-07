package io.github.sndnv.owe.api.effect

import com.typesafe.config.Config
import io.github.sndnv.owe.api.config.ConfigNumbers
import io.github.sndnv.owe.api.map.Distance
import io.github.sndnv.owe.api.map.MapSize

import scala.jdk.CollectionConverters.*

final case class AreaEffect(name: String, range: Int, distance: Distance, falloff: AreaEffect.Falloff) {
  require(name.nonEmpty, "Area effect names must not be empty")
  require(
    range >= 0 && range <= MapSize.MaxDimension,
    s"Range of area effect [$name] must be in [0, ${MapSize.MaxDimension}] but [$range] provided"
  )
}

object AreaEffect {
  trait Falloff {
    def apply(parameters: Vector[Int], distance: Int): Int
  }

  final case class Contribution(effect: String, parameters: Vector[Int])

  object Contribution {
    def apply(config: Config): Contribution =
      Contribution(config.getString("effect"), ConfigNumbers.ints(config, "parameters"))

    def all(config: Config, path: String): Vector[Contribution] =
      config.getConfigList(path).asScala.toVector.map(Contribution(_))
  }
}
