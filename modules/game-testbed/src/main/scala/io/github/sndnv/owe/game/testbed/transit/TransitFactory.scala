package io.github.sndnv.owe.game.testbed.transit

import com.typesafe.config.Config
import io.github.sndnv.owe.api.module.GameModule
import io.github.sndnv.owe.api.module.ModuleFactory
import io.github.sndnv.owe.api.module.ModuleId

object TransitFactory extends ModuleFactory {
  override val id: ModuleId = TransitModule.Id

  override def create(config: Config): GameModule =
    TransitModule(TransitParameters(config.getConfig("parameters")))
}
