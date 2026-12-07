package io.github.sndnv.owe.simulation.map

import io.github.sndnv.owe.api.map.TileLayer
import io.github.sndnv.owe.simulation.store.EntityTypeRegistry

final class LayerRegistry(tileLayers: Seq[TileLayer]) {
  val layers: Vector[TileLayer] = tileLayers.toVector

  private val names = layers.map(_.name)

  require(names.forall(_.nonEmpty), "Tile layer names must not be empty")
  require(
    names.forall(!_.startsWith(EntityTypeRegistry.ReservedPrefix)),
    s"Tile layer names must not start with [${EntityTypeRegistry.ReservedPrefix}] but [${names.mkString(", ")}] provided"
  )
  require(names.diff(names.distinct).isEmpty, s"Duplicate tile layer names found: [${names.diff(names.distinct).mkString(", ")}]")

  val ints: Vector[TileLayer.IntBacked] = layers.collect { case layer: TileLayer.IntBacked => layer }
  val longs: Vector[TileLayer.LongBacked] = layers.collect { case layer: TileLayer.LongBacked => layer }
  val booleans: Vector[TileLayer.OfBoolean] = layers.collect { case layer: TileLayer.OfBoolean => layer }

  require(
    ints.map(_.position) == ints.indices && longs.map(_.position) == longs.indices &&
      booleans.map(_.position) == booleans.indices,
    s"Tile layers [${names.mkString(", ")}] must all be declared, in order, by one TileLayers object"
  )
}

object LayerRegistry {
  val Height: String = s"${EntityTypeRegistry.ReservedPrefix}height"
}
