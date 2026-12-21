package io.github.sndnv.owe.app

import io.github.sndnv.owe.api.module.ModuleFactory
import io.github.sndnv.owe.game.testbed.TestbedFactory
import io.github.sndnv.owe.game.testbed.town.TownFactory
import io.github.sndnv.owe.game.testbed.transit.TransitFactory

object ModuleRegistry {
  val Factories: Seq[ModuleFactory] = Seq(TestbedFactory, TownFactory, TransitFactory)

  def factory(id: String): ModuleFactory =
    Factories
      .find(_.id.value == id)
      .getOrElse(
        throw IllegalArgumentException(
          s"Module [$id] is not registered; registered modules are [${Factories.map(_.id.value).mkString(", ")}]"
        )
      )
}
