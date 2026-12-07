package io.github.sndnv.owe.api.placement

import com.typesafe.config.Config
import io.github.sndnv.owe.api.effect.AreaEffect
import io.github.sndnv.owe.api.map.Footprint
import io.github.sndnv.owe.api.map.Orientation
import io.github.sndnv.owe.api.map.TileOffset

final case class Placement(
  variants: Vector[Placement.Variant],
  orientations: Vector[Orientation] = Vector(Orientation.Rotated0),
  overrides: Vector[Placement.Override] = Vector.empty,
  conditions: Condition = Condition.AllOf(Vector.empty),
  partial: Placement.Partial = Placement.Partial.Skip,
  effects: Vector[AreaEffect.Contribution] = Vector.empty,
  assembly: Placement.Assembly = Placement.Assembly.Slotted,
  demolition: Placement.Demolition = Placement.Demolition.Cascade
) {
  require(variants.nonEmpty, "A placement must have at least one variant")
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
    overrides.forall { item =>
      val derived = variants(item.variant).footprint.oriented(item.orientation)
      item.oriented.footprint.width == derived.width && item.oriented.footprint.height == derived.height
    },
    s"Placement overrides must keep the oriented bounds of their variants but [${overrides.mkString(", ")}] provided"
  )

  def oriented(variant: Int, orientation: Orientation): Placement.Variant = {
    require(variant >= 0 && variant < variants.size, s"Variant must be in [0, ${variants.size}) but [$variant] provided")
    require(orientations.contains(orientation), s"Orientation [$orientation] is not allowed")
    overrides.find(item => item.orientation == orientation && item.variant == variant) match {
      case Some(item) => item.oriented
      case None       =>
        val canonical = variants(variant)
        def transform(offset: TileOffset): TileOffset =
          orientation.transform(offset = offset, width = canonical.footprint.width, height = canonical.footprint.height)
        Placement.Variant(
          footprint = canonical.footprint.oriented(orientation),
          access = canonical.access.map(transform),
          slots = canonical.slots.map(slot => slot.copy(offset = transform(slot.offset)))
        )
    }
  }
}

object Placement {
  final case class Variant(footprint: Footprint, access: Vector[TileOffset] = Vector.empty, slots: Vector[Slot] = Vector.empty)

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
