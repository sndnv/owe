package io.github.sndnv.owe.api.placement

import com.typesafe.config.Config
import com.typesafe.config.ConfigValueType
import io.github.sndnv.owe.api.config.ConfigNumbers
import io.github.sndnv.owe.api.map.TileOffset

import scala.jdk.CollectionConverters.*

sealed trait Condition {
  def label: String
}

object Condition {
  final case class InBounds(tiles: Tiles = Tiles.Footprint, label: String = "in-bounds") extends Condition

  final case class Free(tiles: Tiles = Tiles.Footprint, label: String = "free") extends Condition

  final case class Flat(tolerance: Int = 0, tiles: Tiles = Tiles.Footprint, label: String = "flat") extends Condition

  final case class Height(min: Int, max: Int, tiles: Tiles = Tiles.Footprint, label: String = "height") extends Condition

  final case class Layer(
    layer: String,
    comparison: Comparison,
    value: String,
    quantifier: Quantifier = Quantifier.EveryTile,
    tiles: Tiles = Tiles.Footprint,
    label: String = "layer"
  ) extends Condition

  final case class Near(types: Vector[String], distance: Int, tiles: Tiles = Tiles.Footprint, label: String = "near")
      extends Condition

  final case class Attached(label: String = "attached") extends Condition

  final case class Custom(name: String, label: String) extends Condition

  final case class AllOf(conditions: Vector[Condition], label: String = "all") extends Condition

  final case class AnyOf(conditions: Vector[Condition], label: String = "any") extends Condition

  final case class Not(condition: Condition, label: String = "not") extends Condition

  enum Tiles {
    case Footprint, Access
    case Offsets(offsets: Vector[TileOffset])
  }

  enum Comparison {
    case Equal, NotEqual, Less, LessOrEqual, Greater, GreaterOrEqual
  }

  enum Quantifier {
    case EveryTile, AnyTile
  }

  enum Cost {
    case Constant, Tiles, Search, Custom
  }

  def apply(config: Config): Condition = {
    def labelled(default: String): String = if (config.hasPath("label")) config.getString("label") else default
    config.getString("type") match {
      case "in-bounds" => InBounds(tilesOf(config), labelled("in-bounds"))
      case "free"      => Free(tilesOf(config), labelled("free"))
      case "flat"      =>
        Flat(
          tolerance = if (config.hasPath("tolerance")) ConfigNumbers.int(config, "tolerance") else 0,
          tiles = tilesOf(config),
          label = labelled("flat")
        )
      case "height" =>
        Height(
          min = ConfigNumbers.int(config, "min"),
          max = ConfigNumbers.int(config, "max"),
          tiles = tilesOf(config),
          label = labelled("height")
        )
      case "layer" =>
        Layer(
          layer = config.getString("layer"),
          comparison = comparisonOf(config.getString("comparison")),
          value = config.getString("value"),
          quantifier = quantifierOf(if (config.hasPath("quantifier")) config.getString("quantifier") else "every"),
          tiles = tilesOf(config),
          label = labelled("layer")
        )
      case "near" =>
        Near(
          types = config.getStringList("types").asScala.toVector,
          distance = ConfigNumbers.int(config, "distance"),
          tiles = tilesOf(config),
          label = labelled("near")
        )
      case "attached" => Attached(labelled("attached"))
      case "custom"   => Custom(config.getString("name"), labelled(config.getString("name")))
      case "all"      => AllOf(conditionsOf(config), labelled("all"))
      case "any"      => AnyOf(conditionsOf(config), labelled("any"))
      case "not"      => Not(Condition(config.getConfig("condition")), labelled("not"))
      case other      => throw IllegalArgumentException(s"Unknown condition type [$other]")
    }
  }

  def all(config: Config, path: String): Condition =
    AllOf(config.getConfigList(path).asScala.toVector.map(Condition(_)))

  private def conditionsOf(config: Config): Vector[Condition] =
    config.getConfigList("conditions").asScala.toVector.map(Condition(_))

  private def tilesOf(config: Config): Tiles =
    if (!config.hasPath("tiles")) Tiles.Footprint
    else if (config.getValue("tiles").valueType == ConfigValueType.OBJECT)
      Tiles.Offsets(
        config.getConfig("tiles").getConfigList("offsets").asScala.toVector.map { offset =>
          TileOffset(dx = ConfigNumbers.int(offset, "dx"), dy = ConfigNumbers.int(offset, "dy"))
        }
      )
    else
      config.getString("tiles") match {
        case "footprint" => Tiles.Footprint
        case "access"    => Tiles.Access
        case other       => throw IllegalArgumentException(s"Unknown condition tiles [$other]")
      }

  private def comparisonOf(text: String): Comparison =
    text match {
      case "="   => Comparison.Equal
      case "!="  => Comparison.NotEqual
      case "<"   => Comparison.Less
      case "<="  => Comparison.LessOrEqual
      case ">"   => Comparison.Greater
      case ">="  => Comparison.GreaterOrEqual
      case other => throw IllegalArgumentException(s"Unknown comparison [$other]")
    }

  private def quantifierOf(text: String): Quantifier =
    text match {
      case "every" => Quantifier.EveryTile
      case "any"   => Quantifier.AnyTile
      case other   => throw IllegalArgumentException(s"Unknown quantifier [$other]")
    }
}
