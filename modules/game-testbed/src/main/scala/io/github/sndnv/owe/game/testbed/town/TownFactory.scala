package io.github.sndnv.owe.game.testbed.town

import com.typesafe.config.Config
import io.github.sndnv.owe.api.module.GameModule
import io.github.sndnv.owe.api.module.ModuleFactory
import io.github.sndnv.owe.api.module.ModuleId

object TownFactory extends ModuleFactory {
  override val id: ModuleId = TownModule.Id

  override def create(config: Config): GameModule =
    TownModule(TownParameters(config.getConfig("parameters")))
}
