package io.github.sndnv.owe.runtime.config

import com.typesafe.config.Config
import com.typesafe.config.ConfigFactory
import com.typesafe.config.ConfigRenderOptions
import io.github.sndnv.owe.api.module.GameModule
import io.github.sndnv.owe.api.module.ModuleFactory
import io.github.sndnv.owe.api.module.ModuleId
import io.github.sndnv.owe.game.testbed.TestbedFactory
import io.github.sndnv.owe.runtime.save.Crates
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.mutable

class ModuleLoaderSpec extends AnyFlatSpec with Matchers {
  import ModuleLoaderSpec.Capturing

  "A ModuleLoader" should "build modules from the defaults in their resources" in {
    val loaded = ModuleLoader.load(TestbedFactory, overrides = Seq.empty)

    loaded.module.id shouldBe TestbedFactory.id
    loaded.configHash shouldBe ConfigHash.of(ConfigFactory.parseResources("testbed.conf").getConfig("testbed"))
    loaded.configHash should not be ConfigHash.Empty
  }

  it should "apply overrides in order, the last one winning" in {
    val factory = Capturing(factoryId = "crates")

    val loaded = ModuleLoader.load(factory, overrides = Seq("crates.value = 1", "crates { value = 2, other = 3 }"))

    factory.received.toList shouldBe List("""{"other":3,"value":2}""")
    loaded.configHash shouldBe ConfigHash.of(ConfigFactory.parseString("value = 2, other = 3"))
  }

  it should "resolve substitutions without reading the environment" in {
    val factory = Capturing(factoryId = "crates")

    ModuleLoader.load(
      factory,
      overrides = Seq("crates { base = 3, value = ${crates.base}, home = ${?HOME}, path = ${?PATH} }")
    ): Unit

    factory.received.toList shouldBe List("""{"base":3,"value":3}""")
  }

  it should "pass an empty config to modules without one" in {
    val factory = Capturing(factoryId = "crates")

    val loaded = ModuleLoader.load(factory, overrides = Seq.empty)

    factory.received.toList shouldBe List("{}")
    loaded.configHash shouldBe ConfigHash.Empty
  }

  it should "reject overrides for other modules or with misspelt root keys" in {
    val factory = Capturing(factoryId = "crates")

    the[IllegalArgumentException] thrownBy ModuleLoader.load(
      factory,
      overrides = Seq("crates.value = 1", "elsewhere.value = 1, crate.value = 2")
    ) should have message "requirement failed: Config of module [crates] must only have the root key [crates] but [crate, elsewhere] found"
    an[IllegalArgumentException] should be thrownBy ModuleLoader.load(TestbedFactory, overrides = Seq("testbed-town.value = 1"))
    factory.received shouldBe empty
  }

  it should "reject defaults with misspelt root keys" in {
    val factory = Capturing(factoryId = "typo")

    the[IllegalArgumentException] thrownBy ModuleLoader.load(factory, overrides = Seq.empty) should have message
      "requirement failed: Config of module [typo] must only have the root key [typo] but [typos] found"
    factory.received shouldBe empty
  }

  it should "reject factories that create modules with another ID" in {
    an[IllegalArgumentException] should be thrownBy ModuleLoader.load(Capturing(factoryId = "other"), overrides = Seq.empty)
  }
}

object ModuleLoaderSpec {
  final class Capturing(factoryId: String) extends ModuleFactory {
    val received: mutable.ListBuffer[String] = mutable.ListBuffer.empty

    override val id: ModuleId = ModuleId(factoryId)

    override def create(config: Config): GameModule = {
      received += config.root.render(ConfigRenderOptions.concise())
      Crates.Version1()
    }
  }
}
