package io.github.sndnv.owe.api.movement

import com.typesafe.config.ConfigException
import com.typesafe.config.ConfigFactory
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class PathingSettingsSpec extends AnyFlatSpec with Matchers {
  "PathingSettings" should "be read from config" in {
    PathingSettings(ConfigFactory.parseString("budget = 4096")) shouldBe PathingSettings(budget = 4096)
    PathingSettings(ConfigFactory.parseString("budget = 0")) shouldBe PathingSettings.Disabled
    PathingSettings.Disabled shouldBe PathingSettings(budget = 0)
  }

  it should "require a budget" in {
    a[ConfigException.Missing] should be thrownBy PathingSettings(ConfigFactory.parseString("window = 100"))
  }

  it should "reject budgets that are not integers" in {
    an[IllegalArgumentException] should be thrownBy PathingSettings(ConfigFactory.parseString("budget = 1e30"))
    an[IllegalArgumentException] should be thrownBy PathingSettings(ConfigFactory.parseString("budget = 2.5"))
  }

  it should "reject negative budgets" in {
    noException should be thrownBy PathingSettings(budget = 1)
    an[IllegalArgumentException] should be thrownBy PathingSettings(budget = -1)
  }
}
