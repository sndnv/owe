package io.github.sndnv.owe.api.module.migration

import io.github.sndnv.owe.api.entity.EntityId

final case class EntityTypeState(name: String, entities: Vector[EntityId], columns: Vector[ColumnState])
