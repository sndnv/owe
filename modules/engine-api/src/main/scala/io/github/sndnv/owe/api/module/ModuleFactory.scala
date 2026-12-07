package io.github.sndnv.owe.api.module

import com.typesafe.config.Config

trait ModuleFactory {
  def id: ModuleId

  def create(config: Config): GameModule
}
