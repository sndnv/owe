package io.github.sndnv.owe.api.placement

import com.typesafe.config.ConfigException
import com.typesafe.config.ConfigFactory
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class UndoSettingsSpec extends AnyFlatSpec with Matchers {
  "UndoSettings" should "be read from config" in {
    UndoSettings(ConfigFactory.parseString("window = 100, depth = 10")) shouldBe UndoSettings(window = 100L, depth = 10)
    UndoSettings(ConfigFactory.parseString("window = 0, depth = 0")) shouldBe UndoSettings.Disabled
    UndoSettings.Disabled shouldBe UndoSettings(window = 0L, depth = 0)
  }

  it should "require both settings" in {
    a[ConfigException.Missing] should be thrownBy UndoSettings(ConfigFactory.parseString("window = 100"))
    a[ConfigException.Missing] should be thrownBy UndoSettings(ConfigFactory.parseString("depth = 10"))
  }

  it should "reject settings that are not integers" in {
    an[IllegalArgumentException] should be thrownBy UndoSettings(ConfigFactory.parseString("window = 1e30, depth = 10"))
    an[IllegalArgumentException] should be thrownBy UndoSettings(ConfigFactory.parseString("window = 100, depth = 2.5"))
  }

  it should "reject negative settings" in {
    an[IllegalArgumentException] should be thrownBy UndoSettings(window = -1L, depth = 10)
    an[IllegalArgumentException] should be thrownBy UndoSettings(window = 100L, depth = -1)
  }
}
