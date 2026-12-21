package io.github.sndnv.owe.app

import io.github.sndnv.owe.game.testbed.TestbedFactory
import io.github.sndnv.owe.game.testbed.town.TownFactory
import io.github.sndnv.owe.game.testbed.transit.TransitFactory
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class ModuleRegistrySpec extends AnyFlatSpec with Matchers {
  "A module registry" should "find the testbed modules by their IDs" in {
    ModuleRegistry.factory("testbed") shouldBe TestbedFactory
    ModuleRegistry.factory("testbed-town") shouldBe TownFactory
    ModuleRegistry.factory("testbed-transit") shouldBe TransitFactory
  }

  it should "reject unknown modules" in {
    val unknown = intercept[IllegalArgumentException](ModuleRegistry.factory("unknown"))

    unknown.getMessage shouldBe "Module [unknown] is not registered; registered modules are [testbed, testbed-town, testbed-transit]"
  }
}
