package io.github.sndnv.owe.simulation.map

import io.github.sndnv.owe.api.entity.EntityContext
import io.github.sndnv.owe.api.entity.EntityType
import io.github.sndnv.owe.api.entity.Phase
import io.github.sndnv.owe.api.entity.WakeRequest
import io.github.sndnv.owe.api.entity.column.Column
import io.github.sndnv.owe.api.map.Footprint
import io.github.sndnv.owe.api.map.Orientation
import io.github.sndnv.owe.api.map.TileOffset
import io.github.sndnv.owe.api.placement.Placement

import scala.collection.immutable.BitSet

object TestPlaceables {
  abstract class Idle(typeName: String, typePhase: Phase, typePlacement: Option[Placement])
      extends EntityType(name = typeName, phase = typePhase, placement = typePlacement) {
    override def update(context: EntityContext.Update): WakeRequest = WakeRequest.Never
  }

  object Hut
      extends Idle(
        typeName = "test.hut",
        typePhase = Phase.Buildings,
        typePlacement = Some(
          Placement(
            variants = Vector(
              Placement.Variant(Footprint(width = 3, height = 2, tiles = BitSet(0, 1, 2, 3)), access = Vector(TileOffset(-1, 0))),
              Placement.Variant(Footprint.rectangle(width = 2, height = 2))
            ),
            orientations = Orientation.values.toVector
          )
        )
      ) {
    val level: Column.OfInt = intColumn("level")
  }

  object Wall
      extends Idle(
        typeName = "test.wall",
        typePhase = Phase.Terrain,
        typePlacement = Some(Placement(Vector(Placement.Variant(Footprint.rectangle(width = 1, height = 1)))))
      )

  object Hall
      extends Idle(
        typeName = "test.hall",
        typePhase = Phase.Buildings,
        typePlacement = Some(
          Placement(
            variants = Vector(Placement.Variant(Footprint.rectangle(width = 3, height = 2))),
            orientations = Vector(Orientation.Rotated0, Orientation.Rotated90),
            overrides = Vector(
              Placement.Override(
                orientation = Orientation.Rotated90,
                variant = 0,
                oriented = Placement.Variant(Footprint(width = 2, height = 3, tiles = BitSet(0, 2, 3, 4, 5)))
              )
            )
          )
        )
      )

  object Crate extends Idle(typeName = "test.crate", typePhase = Phase.Walkers, typePlacement = None)

  val placeable: Vector[EntityType] = Vector(Hut, Wall, Hall)

  val all: Seq[EntityType] = placeable :+ Crate
}
