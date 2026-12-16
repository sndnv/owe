package io.github.sndnv.owe.api.movement

import com.typesafe.config.Config
import io.github.sndnv.owe.api.config.ConfigNumbers

import scala.jdk.CollectionConverters.*

final case class CostProfile(
  name: String,
  layers: Vector[CostProfile.Layer],
  maxStep: Int = 0,
  transitions: Vector[String] = Vector.empty
) {
  require(name.nonEmpty, "Cost profile names must not be empty")
  require(
    layers.nonEmpty && layers.map(_.layer).distinct.size == layers.size,
    s"Layers of cost profile [$name] must not be empty or repeated but [${layers.map(_.layer).mkString(", ")}] provided"
  )
  require(maxStep >= 0, s"Maximum step of cost profile [$name] must not be negative but [$maxStep] provided")
  require(
    transitions.distinct.size == transitions.size,
    s"Transitions of cost profile [$name] must not be repeated but [${transitions.mkString(", ")}] provided"
  )
}

object CostProfile {
  val MaxWeight: Int = 65536

  final case class Layer(layer: String, weights: Vector[Weight], ramps: Vector[String] = Vector.empty) {
    require(
      weights.nonEmpty && weights.map(_.movementClass).distinct.size == weights.size,
      s"Weights of layer [$layer] must not be empty or repeat a class but [${weights.map(_.movementClass).mkString(", ")}] provided"
    )
    require(
      ramps.distinct.size == ramps.size,
      s"Ramps of layer [$layer] must not be repeated but [${ramps.mkString(", ")}] provided"
    )
  }

  object Layer {
    def apply(config: Config): Layer =
      Layer(
        layer = config.getString("layer"),
        weights = config.getConfigList("weights").asScala.toVector.map(Weight(_)),
        ramps = if (config.hasPath("ramps")) config.getStringList("ramps").asScala.toVector else Vector.empty
      )
  }

  final case class Weight(movementClass: String, weight: Int) {
    require(
      weight >= 1 && weight <= MaxWeight,
      s"Weight of class [$movementClass] must be in [1, $MaxWeight] but [$weight] provided"
    )
  }

  object Weight {
    def apply(config: Config): Weight =
      Weight(movementClass = config.getString("class"), weight = ConfigNumbers.int(config, "weight"))
  }

  def apply(config: Config): CostProfile =
    CostProfile(
      name = config.getString("name"),
      layers = config.getConfigList("layers").asScala.toVector.map(Layer(_)),
      maxStep = if (config.hasPath("max-step")) ConfigNumbers.int(config, "max-step") else 0,
      transitions = if (config.hasPath("transitions")) config.getStringList("transitions").asScala.toVector else Vector.empty
    )

  def all(config: Config, path: String): Vector[CostProfile] =
    config.getConfigList(path).asScala.toVector.map(CostProfile(_))
}
