package io.github.sndnv.owe.simulation.map

import io.github.sndnv.owe.api.map.TileLayer
import io.github.sndnv.owe.api.map.TileLayers

object TestLayers extends TileLayers {
  val count: TileLayer.OfInt = intLayer("test.count")
  val rate: TileLayer.OfFixed = fixedLayer("test.rate")
  val total: TileLayer.OfLong = longLayer("test.total")
  val since: TileLayer.OfTick = tickLayer("test.since")
  val owner: TileLayer.OfEntityId = entityLayer("test.owner")
  val open: TileLayer.OfBoolean = booleanLayer("test.open")

  val registry: LayerRegistry = LayerRegistry(layers)
}
