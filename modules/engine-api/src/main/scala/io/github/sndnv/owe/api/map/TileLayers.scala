package io.github.sndnv.owe.api.map

import scala.collection.mutable

abstract class TileLayers {
  private val declared = mutable.ArrayBuffer.empty[TileLayer]
  private var intBacked = 0
  private var longBacked = 0
  private var booleans = 0

  final def layers: Seq[TileLayer] = declared.toList

  protected final def intLayer(layerName: String): TileLayer.OfInt =
    declare(new TileLayer.OfInt(layerName, nextIntBacked()))

  protected final def fixedLayer(layerName: String): TileLayer.OfFixed =
    declare(new TileLayer.OfFixed(layerName, nextIntBacked()))

  protected final def longLayer(layerName: String): TileLayer.OfLong =
    declare(new TileLayer.OfLong(layerName, nextLongBacked()))

  protected final def tickLayer(layerName: String): TileLayer.OfTick =
    declare(new TileLayer.OfTick(layerName, nextLongBacked()))

  protected final def entityLayer(layerName: String): TileLayer.OfEntityId =
    declare(new TileLayer.OfEntityId(layerName, nextLongBacked()))

  protected final def booleanLayer(layerName: String): TileLayer.OfBoolean = {
    booleans += 1
    declare(new TileLayer.OfBoolean(layerName, booleans - 1))
  }

  private def declare[L <: TileLayer](layer: L): L = {
    declared += layer
    layer
  }

  private def nextIntBacked(): Int = {
    intBacked += 1
    intBacked - 1
  }

  private def nextLongBacked(): Int = {
    longBacked += 1
    longBacked - 1
  }
}
