package io.github.sndnv.owe.game.testbed.transit

import io.github.sndnv.owe.api.map.TileLayer
import io.github.sndnv.owe.api.map.TileLayers
import io.github.sndnv.owe.api.movement.MovementLayer

object TransitLayers extends TileLayers {
  val ground: TileLayer.OfInt = intLayer("testbed-transit.ground")
  val depth: TileLayer.OfInt = intLayer("testbed-transit.depth")
  val served: TileLayer.OfTick = tickLayer("testbed-transit.served")

  val Street: MovementLayer = MovementLayer(
    name = "testbed-transit.street",
    kind = MovementLayer.Kind.Network,
    classes = Vector("road", "gatehouse", "garden", "ramp")
  )

  val Wall: MovementLayer =
    MovementLayer(name = "testbed-transit.wall", kind = MovementLayer.Kind.Network, classes = Vector("wall"))

  val Land: MovementLayer = MovementLayer(
    name = "testbed-transit.land",
    kind = MovementLayer.Kind.Grid,
    classes = Vector("meadow", "marsh"),
    terrain = Some(ground)
  )

  val Lake: MovementLayer = MovementLayer(
    name = "testbed-transit.lake",
    kind = MovementLayer.Kind.Grid,
    classes = Vector("water"),
    terrain = Some(depth)
  )

  val movement: Seq[MovementLayer] = Seq(Street, Wall, Land, Lake)

  val StairsTransition: String = "testbed-transit.stairs"

  val DockTransition: String = "testbed-transit.dock"
}
