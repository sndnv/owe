package io.github.sndnv.owe.simulation.store

import io.github.sndnv.owe.api.entity.EntityContext
import io.github.sndnv.owe.api.entity.EntityType
import io.github.sndnv.owe.api.entity.Phase
import io.github.sndnv.owe.api.entity.WakeRequest
import io.github.sndnv.owe.api.entity.column.Column

object TestEntityTypes {
  abstract class Inert(typeName: String, typePhase: Phase) extends EntityType(typeName, typePhase) {
    override def update(context: EntityContext.Update): WakeRequest = WakeRequest.Never
  }

  object Tree extends Inert(typeName = "test.tree", typePhase = Phase.Terrain) {
    val growth: Column.OfInt = intColumn("growth")
  }

  object House extends Inert(typeName = "test.house", typePhase = Phase.Buildings) {
    val population: Column.OfInt = intColumn("population")
    val rate: Column.OfFixed = fixedColumn("rate")
    val total: Column.OfLong = longColumn("total")
    val since: Column.OfTick = tickColumn("since")
    val resident: Column.OfEntityId = entityColumn("resident")
    val occupied: Column.OfBoolean = booleanColumn("occupied")
  }

  object Shop extends Inert(typeName = "test.shop", typePhase = Phase.Buildings) {
    val stock: Column.OfInt = intColumn("stock")
  }

  object Walker extends Inert(typeName = "test.walker", typePhase = Phase.Walkers) {
    val steps: Column.OfInt = intColumn("steps")
  }

  val all: Seq[EntityType] = Seq(Tree, House, Shop, Walker)
}
