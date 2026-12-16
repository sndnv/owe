package io.github.sndnv.owe.runtime.save

import io.github.sndnv.owe.protocol.save.Save

trait EngineMigration {
  def fromSchema: Int

  def migrate(save: Save): Save
}

object EngineMigration {
  object AddSpaceMaps extends EngineMigration {
    override val fromSchema: Int = 1

    override def migrate(save: Save): Save = save
  }

  object AddMovement extends EngineMigration {
    override val fromSchema: Int = 2

    override def migrate(save: Save): Save = save
  }
}
