package io.github.sndnv.owe.api.module.migration

import io.github.sndnv.owe.api.core.Fixed
import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.entity.EntityId

enum ColumnState {
  case IntValues(name: String, values: Vector[Int])
  case FixedValues(name: String, values: Vector[Fixed])
  case LongValues(name: String, values: Vector[Long])
  case TickValues(name: String, values: Vector[Tick])
  case EntityIdValues(name: String, values: Vector[EntityId])
  case BooleanValues(name: String, values: Vector[Boolean])

  def name: String
}
