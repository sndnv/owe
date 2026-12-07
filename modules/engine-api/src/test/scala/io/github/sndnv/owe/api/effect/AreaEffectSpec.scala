package io.github.sndnv.owe.api.effect

import com.typesafe.config.ConfigException
import com.typesafe.config.ConfigFactory
import io.github.sndnv.owe.api.map.Distance
import io.github.sndnv.owe.api.map.MapSize
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class AreaEffectSpec extends AnyFlatSpec with Matchers {
  private val falloff: AreaEffect.Falloff = (parameters, distance) => parameters.head - distance

  "An AreaEffect" should "reject empty names and negative ranges" in {
    noException should be thrownBy AreaEffect(name = "appeal", range = 0, distance = Distance.Chebyshev, falloff = falloff)
    noException should be thrownBy AreaEffect(name = "appeal", range = 2, distance = Distance.Chebyshev, falloff = falloff)
    an[IllegalArgumentException] should be thrownBy AreaEffect(
      name = "",
      range = 2,
      distance = Distance.Chebyshev,
      falloff = falloff
    )
    an[IllegalArgumentException] should be thrownBy AreaEffect(
      name = "appeal",
      range = -1,
      distance = Distance.Chebyshev,
      falloff = falloff
    )
  }

  it should "reject ranges beyond the largest map" in {
    noException should be thrownBy AreaEffect(
      name = "appeal",
      range = MapSize.MaxDimension,
      distance = Distance.Chebyshev,
      falloff = falloff
    )
    an[IllegalArgumentException] should be thrownBy AreaEffect(
      name = "appeal",
      range = MapSize.MaxDimension + 1,
      distance = Distance.Chebyshev,
      falloff = falloff
    )
  }

  "An area effect contribution" should "be read from config" in {
    AreaEffect.Contribution(ConfigFactory.parseString("effect = appeal, parameters = [4, -1, 2, 6]")) shouldBe
      AreaEffect.Contribution("appeal", Vector(4, -1, 2, 6))
    AreaEffect.Contribution(ConfigFactory.parseString("effect = noise, parameters = []")) shouldBe
      AreaEffect.Contribution("noise", Vector.empty)
  }

  it should "require an effect and parameters" in {
    a[ConfigException.Missing] should be thrownBy AreaEffect.Contribution(ConfigFactory.parseString("parameters = [1]"))
    a[ConfigException.Missing] should be thrownBy AreaEffect.Contribution(ConfigFactory.parseString("effect = appeal"))
    an[IllegalArgumentException] should be thrownBy AreaEffect.Contribution(
      ConfigFactory.parseString("effect = appeal, parameters = [high]")
    )
    an[IllegalArgumentException] should be thrownBy AreaEffect.Contribution(
      ConfigFactory.parseString("effect = appeal, parameters = [-1.5, 1]")
    )
  }

  they should "be read as lists" in {
    AreaEffect.Contribution.all(
      config = ConfigFactory
        .parseString("effects = [{ effect = appeal, parameters = [3] }, { effect = noise, parameters = [-2, 1] }]"),
      path = "effects"
    ) shouldBe Vector(AreaEffect.Contribution("appeal", Vector(3)), AreaEffect.Contribution("noise", Vector(-2, 1)))
  }
}
