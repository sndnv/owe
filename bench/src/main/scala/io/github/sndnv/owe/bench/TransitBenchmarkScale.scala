package io.github.sndnv.owe.bench

import com.typesafe.config.ConfigFactory
import io.github.sndnv.owe.api.core.FactionId
import io.github.sndnv.owe.api.map.Orientation
import io.github.sndnv.owe.api.module.migration.ColumnState
import io.github.sndnv.owe.api.movement.PathingSettings
import io.github.sndnv.owe.game.testbed.transit.TransitLayers
import io.github.sndnv.owe.game.testbed.transit.TransitLayout
import io.github.sndnv.owe.game.testbed.transit.TransitParameters
import io.github.sndnv.owe.simulation.map.MapContent

object TransitBenchmarkScale {
  val Columns: Int = 21

  val Rows: Int = 32

  def layout(scale: Int): TransitLayout = {
    val factor = Math.sqrt(scale.toDouble / 50.0)
    TransitLayout(
      columns = Math.max(1, Math.round(Columns * factor).toInt),
      rows = Math.max(1, Math.round(Rows * factor).toInt)
    )
  }

  def parameters(layout: TransitLayout): TransitParameters = {
    val defaults =
      TransitParameters(ConfigFactory.parseResources("testbed-transit.conf").getConfig("testbed-transit.parameters"))
    defaults.copy(
      pathing = PathingSettings(budget = defaults.pathing.budget * layout.columns * layout.rows),
      homeInterval = 20L,
      templeInterval = 2L,
      workshopInterval = 10L,
      festivalCadence = 48L,
      festivalOffset = 42L,
      festivalSize = 96
    )
  }

  def map(layout: TransitLayout): MapContent = {
    val tiles = MapContent.rowMajor(layout.size)
    MapContent
      .generate(layout.size)(layout.height)
      .copy(
        layers = Vector(
          ColumnState.IntValues(TransitLayers.ground.name, tiles.map(layout.ground)),
          ColumnState.IntValues(TransitLayers.depth.name, tiles.map(layout.depth))
        ),
        structures = layout.structures.map { structure =>
          MapContent.Structure(
            entityType = structure.entityType,
            origin = structure.origin,
            orientation = Orientation.Rotated0,
            variant = 0,
            faction = FactionId.Empty
          )
        }
      )
  }
}
