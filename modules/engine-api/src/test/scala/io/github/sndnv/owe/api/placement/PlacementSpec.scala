package io.github.sndnv.owe.api.placement

import com.typesafe.config.ConfigException
import com.typesafe.config.ConfigFactory
import io.github.sndnv.owe.api.map.Footprint
import io.github.sndnv.owe.api.map.Orientation
import io.github.sndnv.owe.api.map.Orientation.Rotated0
import io.github.sndnv.owe.api.map.Orientation.Rotated90
import io.github.sndnv.owe.api.map.TileOffset
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.immutable.BitSet

class PlacementSpec extends AnyFlatSpec with Matchers {
  private val shape =
    Placement.Variant(Footprint(width = 3, height = 2, tiles = BitSet(0, 1, 2, 3)), access = Vector(TileOffset(-1, 0)))
  private val square = Placement.Variant(Footprint.rectangle(width = 2, height = 2))
  private val replacement = Placement.Variant(Footprint.rectangle(width = 2, height = 3), access = Vector(TileOffset(0, 3)))
  private val squareReplacement = square.copy(access = Vector(TileOffset(0, 2)))

  "A Placement" should "allow the canonical orientation by default" in {
    Placement(Vector(square)).orientations shouldBe Vector(Rotated0)
    Placement(Vector(square)).oriented(variant = 0, Rotated0) shouldBe square
  }

  it should "skip blocked tiles of lines and areas by default" in {
    Placement(Vector(square)).partial shouldBe Placement.Partial.Skip
  }

  "A partial placement policy" should "be read from config" in {
    Placement.Partial(ConfigFactory.parseString("partial = skip")) shouldBe Placement.Partial.Skip
    Placement.Partial(ConfigFactory.parseString("partial = reject")) shouldBe Placement.Partial.Reject
    an[IllegalArgumentException] should be thrownBy Placement.Partial(ConfigFactory.parseString("partial = sometimes"))
    a[ConfigException.Missing] should be thrownBy Placement.Partial(ConfigFactory.empty())
  }

  it should "orient the footprints and access tiles of its variants" in {
    val placement = Placement(Vector(shape, square), orientations = Orientation.values.toVector)

    Orientation.values.foreach { orientation =>
      placement.oriented(variant = 0, orientation) shouldBe Placement.Variant(
        footprint = shape.footprint.oriented(orientation),
        access = Vector(orientation.transform(offset = TileOffset(-1, 0), width = 3, height = 2))
      )
      placement.oriented(variant = 1, orientation) shouldBe square
    }
    placement.oriented(variant = 0, Rotated90).access shouldBe Vector(TileOffset(1, -1))
  }

  it should "use overrides for their orientation and variant" in {
    val placement = Placement(
      variants = Vector(shape, square),
      orientations = Vector(Rotated0, Rotated90),
      overrides = Vector(
        Placement.Override(orientation = Rotated90, variant = 0, oriented = replacement),
        Placement.Override(orientation = Rotated0, variant = 1, oriented = squareReplacement)
      )
    )

    placement.oriented(variant = 0, Rotated90) shouldBe replacement
    placement.oriented(variant = 0, Rotated0) shouldBe shape
    placement.oriented(variant = 1, Rotated90) shouldBe square
    placement.oriented(variant = 1, Rotated0) shouldBe squareReplacement
  }

  it should "reject overrides that change the oriented bounds of their variants" in {
    an[IllegalArgumentException] should be thrownBy Placement(
      variants = Vector(shape),
      orientations = Vector(Rotated0, Rotated90),
      overrides = Vector(Placement.Override(orientation = Rotated90, variant = 0, oriented = shape))
    )
    an[IllegalArgumentException] should be thrownBy Placement(
      variants = Vector(shape),
      orientations = Vector(Rotated0, Rotated90),
      overrides = Vector(
        Placement.Override(
          orientation = Rotated90,
          variant = 0,
          oriented = Placement.Variant(Footprint.rectangle(width = 2, height = 2))
        )
      )
    )
  }

  it should "reject unknown variants and orientations that are not allowed" in {
    val placement = Placement(Vector(shape))

    an[IllegalArgumentException] should be thrownBy placement.oriented(variant = 1, Rotated0)
    an[IllegalArgumentException] should be thrownBy placement.oriented(variant = -1, Rotated0)
    an[IllegalArgumentException] should be thrownBy placement.oriented(variant = 0, Rotated90)
  }

  it should "reject invalid placements" in {
    an[IllegalArgumentException] should be thrownBy Placement(Vector.empty)
    an[IllegalArgumentException] should be thrownBy Placement(Vector(shape), orientations = Vector.empty)
    an[IllegalArgumentException] should be thrownBy Placement(Vector(shape), orientations = Vector(Rotated0, Rotated0))
    an[IllegalArgumentException] should be thrownBy Placement(
      Vector(shape),
      overrides = Vector(Placement.Override(orientation = Rotated90, variant = 0, oriented = replacement))
    )
    an[IllegalArgumentException] should be thrownBy Placement(
      Vector(shape),
      overrides = Vector(Placement.Override(orientation = Rotated0, variant = 1, oriented = replacement))
    )
    an[IllegalArgumentException] should be thrownBy Placement(
      Vector(shape),
      overrides = Vector(Placement.Override(orientation = Rotated0, variant = -1, oriented = replacement))
    )
    an[IllegalArgumentException] should be thrownBy Placement(
      Vector(shape),
      overrides = Vector(
        Placement.Override(orientation = Rotated0, variant = 0, oriented = replacement),
        Placement.Override(orientation = Rotated0, variant = 0, oriented = square)
      )
    )
  }

  it should "orient the slots of its variants" in {
    val slotted = shape.copy(slots = Vector(Placement.Slot(TileOffset(2, 0), Vector("test.statue", "test.altar"))))
    val placement = Placement(Vector(slotted), orientations = Orientation.values.toVector)

    Orientation.values.foreach { orientation =>
      placement.oriented(variant = 0, orientation).slots shouldBe Vector(
        Placement.Slot(
          orientation.transform(offset = TileOffset(2, 0), width = 3, height = 2),
          Vector("test.statue", "test.altar")
        )
      )
    }
    placement.oriented(variant = 0, Rotated90).slots.map(_.offset) shouldBe Vector(TileOffset(1, 2))
  }

  it should "reject overrides that change the slots of their variants and slots without types" in {
    val slotted = shape.copy(slots = Vector(Placement.Slot(TileOffset(2, 0), Vector("test.statue"))))
    val moved = replacement.copy(slots = Vector(Placement.Slot(TileOffset(0, 2), Vector("test.statue"))))

    noException should be thrownBy Placement(
      variants = Vector(slotted),
      orientations = Vector(Rotated0, Rotated90),
      overrides = Vector(Placement.Override(orientation = Rotated90, variant = 0, oriented = moved))
    )
    an[IllegalArgumentException] should be thrownBy Placement(
      variants = Vector(slotted),
      orientations = Vector(Rotated0, Rotated90),
      overrides = Vector(Placement.Override(orientation = Rotated90, variant = 0, oriented = replacement))
    )
    an[IllegalArgumentException] should be thrownBy Placement(
      variants = Vector(slotted),
      orientations = Vector(Rotated0, Rotated90),
      overrides = Vector(
        Placement.Override(
          orientation = Rotated90,
          variant = 0,
          oriented = moved.copy(slots = moved.slots.map(_.copy(types = Vector("other"))))
        )
      )
    )
    an[IllegalArgumentException] should be thrownBy Placement.Slot(TileOffset(0, 0), Vector.empty)
  }

  it should "assemble slotted structures and cascade demolitions by default" in {
    Placement(Vector(square)).assembly shouldBe Placement.Assembly.Slotted
    Placement(Vector(square)).demolition shouldBe Placement.Demolition.Cascade
  }

  "An assembly" should "be read from config" in {
    Placement.Assembly(ConfigFactory.parseString("assembly = atomic")) shouldBe Placement.Assembly.Atomic
    Placement.Assembly(ConfigFactory.parseString("assembly = slotted")) shouldBe Placement.Assembly.Slotted
    an[IllegalArgumentException] should be thrownBy Placement.Assembly(ConfigFactory.parseString("assembly = loose"))
    a[ConfigException.Missing] should be thrownBy Placement.Assembly(ConfigFactory.empty())
  }

  "A demolition policy" should "be read from config" in {
    Placement.Demolition(ConfigFactory.parseString("demolition = cascade")) shouldBe Placement.Demolition.Cascade
    Placement.Demolition(ConfigFactory.parseString("demolition = orphan")) shouldBe Placement.Demolition.Orphan
    Placement.Demolition(ConfigFactory.parseString("demolition = forbid")) shouldBe Placement.Demolition.Forbid
    an[IllegalArgumentException] should be thrownBy Placement.Demolition(ConfigFactory.parseString("demolition = keep"))
    a[ConfigException.Missing] should be thrownBy Placement.Demolition(ConfigFactory.empty())
  }
}
