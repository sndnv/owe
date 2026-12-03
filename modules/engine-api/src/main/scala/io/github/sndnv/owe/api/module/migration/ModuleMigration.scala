package io.github.sndnv.owe.api.module.migration

trait ModuleMigration {
  def fromSchema: Int

  def migrate(entityTypes: Vector[EntityTypeState]): Vector[EntityTypeState]
}
