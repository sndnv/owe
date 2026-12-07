package io.github.sndnv.owe.api.map

import io.github.sndnv.owe.api.map.Orientation.Mirrored0
import io.github.sndnv.owe.api.map.Orientation.Mirrored180
import io.github.sndnv.owe.api.map.Orientation.Mirrored270
import io.github.sndnv.owe.api.map.Orientation.Mirrored90
import io.github.sndnv.owe.api.map.Orientation.Rotated0
import io.github.sndnv.owe.api.map.Orientation.Rotated180
import io.github.sndnv.owe.api.map.Orientation.Rotated270
import io.github.sndnv.owe.api.map.Orientation.Rotated90
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.annotation.tailrec

class OrientationSpec extends AnyFlatSpec with Matchers {
  private val width = 3
  private val height = 2

  private val offsets = for (y <- -1 to height; x <- -1 to width) yield TileOffset(dx = x, dy = y)

  @tailrec
  private def turn(offset: TileOffset, quarterTurns: Int, width: Int, height: Int): TileOffset =
    if (quarterTurns == 0) offset
    else
      turn(
        offset = Rotated90.transform(offset = offset, width = width, height = height),
        quarterTurns = quarterTurns - 1,
        width = height,
        height = width
      )

  "An Orientation" should "move the top-left corner of its bounds" in {
    val corner = TileOffset(dx = 0, dy = 0)

    Rotated0.transform(offset = corner, width = width, height = height) shouldBe TileOffset(dx = 0, dy = 0)
    Rotated90.transform(offset = corner, width = width, height = height) shouldBe TileOffset(dx = 1, dy = 0)
    Rotated180.transform(offset = corner, width = width, height = height) shouldBe TileOffset(dx = 2, dy = 1)
    Rotated270.transform(offset = corner, width = width, height = height) shouldBe TileOffset(dx = 0, dy = 2)
    Mirrored0.transform(offset = corner, width = width, height = height) shouldBe TileOffset(dx = 2, dy = 0)
    Mirrored90.transform(offset = corner, width = width, height = height) shouldBe TileOffset(dx = 1, dy = 2)
    Mirrored180.transform(offset = corner, width = width, height = height) shouldBe TileOffset(dx = 0, dy = 1)
    Mirrored270.transform(offset = corner, width = width, height = height) shouldBe TileOffset(dx = 0, dy = 0)
  }

  it should "swap the axes of its bounds for odd quarter turns" in {
    Orientation.values.filter(_.swapsAxes).toSeq shouldBe Seq(Rotated90, Rotated270, Mirrored90, Mirrored270)
  }

  it should "map its bounds onto the oriented bounds" in {
    Orientation.values.foreach { orientation =>
      val (orientedWidth, orientedHeight) = if (orientation.swapsAxes) (height, width) else (width, height)
      val mapped =
        for (y <- 0 until height; x <- 0 until width)
          yield orientation.transform(offset = TileOffset(dx = x, dy = y), width = width, height = height)

      mapped.sortBy(offset => (offset.dy, offset.dx)) shouldBe
        (for (y <- 0 until orientedHeight; x <- 0 until orientedWidth) yield TileOffset(dx = x, dy = y))
    }
  }

  it should "return to the original offsets after four quarter turns" in {
    offsets.map(offset => turn(offset = offset, quarterTurns = 4, width = width, height = height)) shouldBe offsets
  }

  it should "return to the original offsets after mirroring twice" in {
    offsets.map(offset =>
      Mirrored0.transform(
        offset = Mirrored0.transform(offset = offset, width = width, height = height),
        width = width,
        height = height
      )
    ) shouldBe offsets
  }

  it should "mirror first and then turn" in {
    Orientation.values.foreach { orientation =>
      val expected = offsets.map { offset =>
        val mirrored =
          if (orientation.mirrored) Mirrored0.transform(offset = offset, width = width, height = height) else offset
        turn(offset = mirrored, quarterTurns = orientation.quarterTurns, width = width, height = height)
      }

      offsets.map(offset => orientation.transform(offset = offset, width = width, height = height)) shouldBe expected
    }
  }

  it should "be created from valid values" in {
    Orientation.values.foreach(orientation => Orientation.fromValue(orientation.ordinal) shouldBe orientation)
    Orientation.fromValue(0) shouldBe Rotated0
    Orientation.fromValue(7) shouldBe Mirrored270
  }

  it should "keep the order that saves, maps and replays store" in {
    Orientation.values.toSeq shouldBe Seq(
      Rotated0,
      Rotated90,
      Rotated180,
      Rotated270,
      Mirrored0,
      Mirrored90,
      Mirrored180,
      Mirrored270
    )
  }

  it should "reject invalid values" in {
    the[IllegalArgumentException] thrownBy Orientation.fromValue(8) should have message
      "requirement failed: Orientation must be in [0, 8) but [8] provided"
    an[IllegalArgumentException] should be thrownBy Orientation.fromValue(-1)
  }
}
