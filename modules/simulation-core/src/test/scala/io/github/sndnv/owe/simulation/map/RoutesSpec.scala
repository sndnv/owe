package io.github.sndnv.owe.simulation.map

import io.github.sndnv.owe.api.input.Routing
import io.github.sndnv.owe.api.map.TileCoordinate
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class RoutesSpec extends AnyFlatSpec with Matchers {
  "Routes" should "follow straight lines along the axis with the larger distance" in {
    straight((2, 3), (5, 3)) shouldBe tiles((2, 3), (3, 3), (4, 3), (5, 3))
    straight((5, 3), (2, 3)) shouldBe tiles((5, 3), (4, 3), (3, 3), (2, 3))
    straight((2, 3), (2, 1)) shouldBe tiles((2, 3), (2, 2), (2, 1))
    straight((2, 1), (2, 3)) shouldBe tiles((2, 1), (2, 2), (2, 3))
    straight((2, 3), (5, 4)) shouldBe tiles((2, 3), (3, 3), (4, 3), (5, 3))
    straight((2, 3), (3, 7)) shouldBe tiles((2, 3), (2, 4), (2, 5), (2, 6), (2, 7))
    straight((2, 3), (4, 5)) shouldBe tiles((2, 3), (3, 3), (4, 3))
    straight((2, 3), (2, 3)) shouldBe tiles((2, 3))
  }

  they should "follow L-shaped lines horizontally first" in {
    lShaped((2, 2), (4, 5)) shouldBe tiles((2, 2), (3, 2), (4, 2), (4, 3), (4, 4), (4, 5))
    lShaped((4, 5), (2, 2)) shouldBe tiles((4, 5), (3, 5), (2, 5), (2, 4), (2, 3), (2, 2))
    lShaped((2, 5), (4, 2)) shouldBe tiles((2, 5), (3, 5), (4, 5), (4, 4), (4, 3), (4, 2))
    lShaped((4, 2), (2, 5)) shouldBe tiles((4, 2), (3, 2), (2, 2), (2, 3), (2, 4), (2, 5))
    lShaped((2, 2), (2, 4)) shouldBe tiles((2, 2), (2, 3), (2, 4))
    lShaped((2, 2), (4, 2)) shouldBe tiles((2, 2), (3, 2), (4, 2))
    lShaped((2, 2), (2, 2)) shouldBe tiles((2, 2))
  }

  private def straight(from: (Int, Int), to: (Int, Int)): Vector[TileCoordinate] =
    Routes.line(
      from = TileCoordinate(x = from._1, y = from._2),
      to = TileCoordinate(x = to._1, y = to._2),
      routing = Routing.Straight
    )

  private def lShaped(from: (Int, Int), to: (Int, Int)): Vector[TileCoordinate] =
    Routes.line(
      from = TileCoordinate(x = from._1, y = from._2),
      to = TileCoordinate(x = to._1, y = to._2),
      routing = Routing.LShape
    )

  private def tiles(positions: (Int, Int)*): Vector[TileCoordinate] =
    positions.toVector.map((x, y) => TileCoordinate(x = x, y = y))
}
