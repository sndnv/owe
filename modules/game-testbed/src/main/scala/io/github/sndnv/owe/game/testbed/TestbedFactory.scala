package io.github.sndnv.owe.game.testbed

import com.typesafe.config.Config
import io.github.sndnv.owe.api.config.ConfigNumbers
import io.github.sndnv.owe.api.module.GameModule
import io.github.sndnv.owe.api.module.ModuleFactory
import io.github.sndnv.owe.api.module.ModuleId

object TestbedFactory extends ModuleFactory {
  override val id: ModuleId = TestbedModule.Id

  override def create(config: Config): GameModule =
    TestbedModule(
      clusters = ConfigNumbers.int(config, "clusters"),
      parameters = TestbedParameters(config.getConfig("parameters"))
    )
}
