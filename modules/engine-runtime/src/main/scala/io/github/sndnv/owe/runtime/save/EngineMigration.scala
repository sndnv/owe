package io.github.sndnv.owe.runtime.save

import io.github.sndnv.owe.protocol.save.Save

trait EngineMigration {
  def fromSchema: Int

  def migrate(save: Save): Save
}
