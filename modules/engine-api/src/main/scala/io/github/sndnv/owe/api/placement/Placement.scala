package io.github.sndnv.owe.api.placement

import com.typesafe.config.Config
import io.github.sndnv.owe.api.config.ConfigNumbers
import io.github.sndnv.owe.api.effect.AreaEffect
import io.github.sndnv.owe.api.map.Distance
import io.github.sndnv.owe.api.map.Footprint
import io.github.sndnv.owe.api.map.MapSize
import io.github.sndnv.owe.api.map.Orientation
import io.github.sndnv.owe.api.map.TileOffset

import scala.jdk.CollectionConverters.*

final case class Placement(
  variants: Vector[Placement.Variant],
  orientations: Vector[Orientation] = Vector(Orientation.Rotated0),
  overrides: Vector[Placement.Override] = Vector.empty,
  conditions: Condition = Condition.AllOf(Vector.empty),
  partial: Placement.Partial = Placement.Partial.Skip,
  effects: Vector[AreaEffect.Contribution] = Vector.empty,
  assembly: Placement.Assembly = Placement.Assembly.Slotted,
  demolition: Placement.Demolition = Placement.Demolition.Cascade,
  surfaces: Vector[Placement.Surface] = Vector.empty,
  attachment: Option[Placement.Attachment] = None
) {
  require(variants.nonEmpty, "A placement must have at least one variant")
  require(
    surfaces.map(_.layer).distinct.size == surfaces.size,
    s"Placement surfaces must not repeat a layer but [${surfaces.mkString(", ")}] provided"
  )
  require(
    orientations.nonEmpty && orientations == orientations.distinct,
    s"Placement orientations must not be empty or repeated but [${orientations.mkString(", ")}] provided"
  )
  require(
    overrides.forall(item => orientations.contains(item.orientation) && item.variant >= 0 && item.variant < variants.size),
    s"Placement overrides must use allowed orientations and existing variants but [${overrides.mkString(", ")}] provided"
  )
  require(
    overrides.map(item => (item.orientation, item.variant)).distinct.size == overrides.size,
    s"Placement overrides must not repeat an orientation and variant but [${overrides.mkString(", ")}] provided"
  )
  require(
    overrides.forall(item => item.oriented.slots.map(_.types) == variants(item.variant).slots.map(_.types)),
    s"Placement overrides must keep the slots of their variants but [${overrides.mkString(", ")}] provided"
  )
  require(
    overrides.forall(item =>
      item.oriented.passages.map(_.transition).sorted == variants(item.variant).passages.map(_.transition).sorted
    ),
    s"Placement overrides must keep the passages of their variants but [${overrides.mkString(", ")}] provided"
  )
  require(
    overrides.forall { item =>
      val derived = variants(item.variant).footprint.oriented(item.orientation)
      item.oriented.footprint.width == derived.width && item.oriented.footprint.height == derived.height
    },
    s"Placement overrides must keep the oriented bounds of their variants but [${overrides.mkString(", ")}] provided"
  )

  private val orientedVariants: Vector[Vector[Option[Placement.Variant]]] =
    variants.indices.toVector.map { variant =>
      Orientation.values.toVector.map { orientation =>
        Option.when(orientations.contains(orientation)) {
          overrides.find(item => item.orientation == orientation && item.variant == variant) match {
            case Some(item) => item.oriented
            case None       =>
              val canonical = variants(variant)
              def transform(offset: TileOffset): TileOffset =
                orientation.transform(offset = offset, width = canonical.footprint.width, height = canonical.footprint.height)
              Placement.Variant(
                footprint = canonical.footprint.oriented(orientation),
                access = canonical.access.map(transform),
                slots = canonical.slots.map(slot => slot.copy(offset = transform(slot.offset))),
                passages = canonical.passages.map(passage => passage.copy(offset = transform(passage.offset)))
              )
          }
        }
      }
    }

  def oriented(variant: Int, orientation: Orientation): Placement.Variant = {
    require(variant >= 0 && variant < variants.size, s"Variant must be in [0, ${variants.size}) but [$variant] provided")
    orientedVariants(variant)(orientation.ordinal) match {
      case Some(found) => found
      case None        => throw IllegalArgumentException(s"Orientation [$orientation] is not allowed")
    }
  }
}

object Placement {
  final case class Variant(
    footprint: Footprint,
    access: Vector[TileOffset] = Vector.empty,
    slots: Vector[Slot] = Vector.empty,
    passages: Vector[Passage] = Vector.empty
  ) {
    require(
      passages.forall(passage => footprint.contains(passage.offset)) && passages.distinct.size == passages.size,
      s"Passages must be distinct and on the footprint but [${passages.mkString(", ")}] provided"
    )
  }

  final case class Passage(transition: String, offset: TileOffset)

  final case class Surface(layer: String, movementClass: String)

  object Surface {
    def apply(config: Config): Surface =
      Surface(layer = config.getString("layer"), movementClass = config.getString("class"))

    def all(config: Config, path: String): Vector[Surface] =
      config.getConfigList(path).asScala.toVector.map(Surface(_))
  }

  final case class Attachment(layer: String, distance: Int, metric: Distance) {
    private val limit = metric match {
      case Distance.SquaredEuclidean => MapSize.MaxDimension * MapSize.MaxDimension
      case _                         => MapSize.MaxDimension
    }

    require(distance >= 0 && distance <= limit, s"Attachment distance must be in [0, $limit] but [$distance] provided")
  }

  object Attachment {
    def apply(config: Config): Attachment =
      Attachment(
        layer = config.getString("layer"),
        distance = ConfigNumbers.int(config, "distance"),
        metric = config.getString("metric") match {
          case "chebyshev"         => Distance.Chebyshev
          case "manhattan"         => Distance.Manhattan
          case "squared-euclidean" => Distance.SquaredEuclidean
          case other               =>
            throw IllegalArgumentException(
              s"Attachment metric must be [chebyshev], [manhattan] or [squared-euclidean] but [$other] provided"
            )
        }
      )
  }

  final case class Slot(offset: TileOffset, types: Vector[String]) {
    require(types.nonEmpty, s"Slot at [${offset.dx}, ${offset.dy}] must allow at least one entity type")
  }

  final case class Override(orientation: Orientation, variant: Int, oriented: Variant)

  enum Partial {
    case Skip, Reject
  }

  object Partial {
    def apply(config: Config): Partial =
      config.getString("partial") match {
        case "skip"   => Partial.Skip
        case "reject" => Partial.Reject
        case other    => throw IllegalArgumentException(s"Partial policy must be [skip] or [reject] but [$other] provided")
      }
  }

  enum Assembly {
    case Atomic, Slotted
  }

  object Assembly {
    def apply(config: Config): Assembly =
      config.getString("assembly") match {
        case "atomic"  => Assembly.Atomic
        case "slotted" => Assembly.Slotted
        case other     => throw IllegalArgumentException(s"Assembly must be [atomic] or [slotted] but [$other] provided")
      }
  }

  enum Demolition {
    case Cascade, Orphan, Forbid
  }

  object Demolition {
    def apply(config: Config): Demolition =
      config.getString("demolition") match {
        case "cascade" => Demolition.Cascade
        case "orphan"  => Demolition.Orphan
        case "forbid"  => Demolition.Forbid
        case other     =>
          throw IllegalArgumentException(s"Demolition policy must be [cascade], [orphan] or [forbid] but [$other] provided")
      }
  }
}
