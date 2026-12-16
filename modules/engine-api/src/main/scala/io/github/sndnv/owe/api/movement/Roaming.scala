package io.github.sndnv.owe.api.movement

import com.typesafe.config.Config
import io.github.sndnv.owe.api.config.ConfigNumbers

import scala.jdk.CollectionConverters.*

final case class Roaming(
  layer: String,
  shortDistance: Int,
  longDistance: Int,
  longWalk: Roaming.LongWalk,
  directions: Vector[Roaming.Direction],
  junctionChoice: Roaming.JunctionChoice,
  blockedBy: Vector[String] = Vector.empty,
  extraWalkable: Vector[String] = Vector.empty
) {
  require(layer.nonEmpty, "Roaming layers must not be empty")
  require(
    shortDistance >= 1 && shortDistance <= longDistance,
    s"Roaming distances must be positive with the short one not above the long one but [$shortDistance] and [$longDistance] provided"
  )
  require(
    directions.nonEmpty && directions.distinct.size == directions.size,
    s"Roaming directions must not be empty or repeated but [${directions.mkString(", ")}] provided"
  )
  require(
    (blockedBy ++ extraWalkable).distinct.size == blockedBy.size + extraWalkable.size,
    s"Roaming classes must not be repeated or both blocked and walkable but [${blockedBy.mkString(", ")}] and [${extraWalkable.mkString(", ")}] provided"
  )
}

object Roaming {
  sealed trait LongWalk

  object LongWalk {
    final case class Every(walks: Int) extends LongWalk {
      require(walks >= 1, s"Long walks must come every one or more walks but [$walks] provided")
    }

    final case class OneIn(walks: Int) extends LongWalk {
      require(walks >= 1, s"Long walks must come one in one or more walks but [$walks] provided")
    }

    def apply(config: Config): LongWalk =
      (config.hasPath("every"), config.hasPath("one-in")) match {
        case (true, false) => Every(ConfigNumbers.int(config, "every"))
        case (false, true) => OneIn(ConfigNumbers.int(config, "one-in"))
        case _             => throw IllegalArgumentException("Long walks must set exactly one of [every] and [one-in]")
      }
  }

  enum Direction {
    case North, East, South, West
  }

  enum JunctionChoice {
    case Uniform, UniformWithoutReverse
  }

  def apply(config: Config): Roaming =
    Roaming(
      layer = config.getString("layer"),
      shortDistance = ConfigNumbers.int(config, "short-distance"),
      longDistance = ConfigNumbers.int(config, "long-distance"),
      longWalk = LongWalk(config.getConfig("long-walk")),
      directions = config.getStringList("directions").asScala.toVector.map {
        case "north" => Direction.North
        case "east"  => Direction.East
        case "south" => Direction.South
        case "west"  => Direction.West
        case other   =>
          throw IllegalArgumentException(s"Roaming direction must be [north], [east], [south] or [west] but [$other] provided")
      },
      junctionChoice = config.getString("junction-choice") match {
        case "uniform"                 => JunctionChoice.Uniform
        case "uniform-without-reverse" => JunctionChoice.UniformWithoutReverse
        case other                     =>
          throw IllegalArgumentException(
            s"Junction choice must be [uniform] or [uniform-without-reverse] but [$other] provided"
          )
      },
      blockedBy = if (config.hasPath("blocked-by")) config.getStringList("blocked-by").asScala.toVector else Vector.empty,
      extraWalkable =
        if (config.hasPath("extra-walkable")) config.getStringList("extra-walkable").asScala.toVector else Vector.empty
    )
}
