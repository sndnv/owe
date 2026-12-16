package io.github.sndnv.owe.game.testbed.transit

import io.github.sndnv.owe.api.map.MapSize
import io.github.sndnv.owe.api.map.TileCoordinate

final case class TransitLayout(columns: Int, rows: Int) {
  val size: MapSize = MapSize(width = columns * TransitLayout.Width, height = rows * TransitLayout.Height)

  val structures: Vector[TransitLayout.Structure] = {
    val connectors = if (columns * rows > 1) TransitLayout.Connectors else Vector.empty
    for {
      row <- (0 until rows).toVector
      column <- 0 until columns
      structure <- TransitLayout.District ++ connectors
    } yield structure.copy(origin =
      TileCoordinate(
        x = column * TransitLayout.Width + structure.origin.x,
        y = row * TransitLayout.Height + structure.origin.y
      )
    )
  }

  def height(tile: TileCoordinate): Int =
    if (localX(tile) >= 30 && localY(tile) <= 5) 1 else 0

  def ground(tile: TileCoordinate): Int =
    if (isWater(tile)) 0
    else if (localX(tile) >= 34 && localX(tile) <= 40 && localY(tile) >= 18 && localY(tile) <= 26)
      TransitLayers.Land.classValue("marsh")
    else TransitLayers.Land.classValue("meadow")

  def depth(tile: TileCoordinate): Int =
    if (isWater(tile)) TransitLayers.Lake.classValue("water") else 0

  private def isWater(tile: TileCoordinate): Boolean = {
    val x = localX(tile)
    val y = localY(tile)
    x >= 6 && x <= 30 && y >= 20 && !(x >= 17 && x <= 23 && y >= 24 && y <= 28)
  }

  private def localX(tile: TileCoordinate): Int = tile.x % TransitLayout.Width

  private def localY(tile: TileCoordinate): Int = tile.y % TransitLayout.Height
}

object TransitLayout {
  final case class Structure(entityType: String, origin: TileCoordinate)

  val Width: Int = 48

  val Height: Int = 32

  val District: Vector[Structure] =
    Vector(
      place("road", (2 to 45).filter(_ != 20).map(x => (x, 8))),
      place("gatehouse", Vector((20, 8))),
      place("road", (9 to 18).map(y => (8, y)) ++ (3 to 7).map(x => (x, 18))),
      place("stairs", Vector((2, 9), (2, 18))),
      place("wall", (10 to 17).map(y => (2, y))),
      place("dock", Vector((8, 19), (17, 26))),
      place("road", Vector((18, 26), (19, 26), (20, 26))),
      place("road", Vector((12, 7), (16, 7))),
      place("garden", (12 to 16).map(x => (x, 6))),
      place("road", (2 to 7).map(y => (24, y)) ++ (9 to 14).map(y => (24, y))),
      place("road", Vector((34, 7), (34, 5), (34, 4)) ++ (4 to 7).map(y => (42, y)) ++ (30 to 45).map(x => (x, 3))),
      place("ramp", Vector((34, 6))),
      place("storage", Vector((4, 9), (36, 1), (18, 27))),
      place("workshop", Vector((25, 4))),
      place("temple", Vector((9, 10), (25, 10))),
      place(
        "home",
        Vector(
          (6, 7),
          (7, 7),
          (6, 9),
          (7, 9),
          (18, 9),
          (19, 9),
          (22, 9),
          (23, 9),
          (28, 7),
          (29, 7),
          (36, 9),
          (37, 9),
          (31, 2),
          (43, 2)
        )
      ),
      place("monument", Vector((42, 22)))
    ).flatten

  val Connectors: Vector[Structure] =
    Vector(
      place("road", Vector((0, 8), (1, 8), (46, 8), (47, 8))),
      place("road", (0 to 5).map(y => (46, y)) ++ Vector((46, 7)) ++ (9 to 30).map(y => (46, y))),
      place("ramp", Vector((46, 6), (46, 31)))
    ).flatten

  val SingleDistrict: TransitLayout = TransitLayout(columns = 1, rows = 1)

  private def place(name: String, tiles: Seq[(Int, Int)]): Vector[Structure] =
    tiles.toVector.map((x, y) => Structure(entityType = s"testbed-transit.$name", origin = TileCoordinate(x = x, y = y)))
}
