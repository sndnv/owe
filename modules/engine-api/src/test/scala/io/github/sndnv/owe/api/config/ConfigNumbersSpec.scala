package io.github.sndnv.owe.api.config

import com.typesafe.config.ConfigException
import com.typesafe.config.ConfigFactory
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class ConfigNumbersSpec extends AnyFlatSpec with Matchers {
  private val config = ConfigFactory.parseString(
    """
      |small = 42, negative = -7, quoted = "12", large = 3000000000
      |fraction = 2.5, whole = 3.0, exponent = 1e3, text = many, flag = true, nested { value = 1 }
      |list = [1, -2, "3"], fractions = [1, 1.5], mixed = [1, many]
      |""".stripMargin
  )

  "Config numbers" should "read integers exactly" in {
    ConfigNumbers.int(config, "small") shouldBe 42
    ConfigNumbers.int(config, "negative") shouldBe -7
    ConfigNumbers.int(config, "quoted") shouldBe 12
    ConfigNumbers.long(config, "large") shouldBe 3000000000L
    ConfigNumbers.ints(config, "list") shouldBe Vector(1, -2, 3)
  }

  they should "reject values that are not integers in range" in {
    Seq("fraction", "whole", "exponent", "text", "flag", "large").foreach { path =>
      the[IllegalArgumentException] thrownBy ConfigNumbers.int(config, path) should have message
        s"Config value [$path] must be an integer in [-2147483648, 2147483647] but [${config.getString(path)}] provided"
    }
    Seq("fraction", "whole", "exponent", "text", "flag").foreach { path =>
      the[IllegalArgumentException] thrownBy ConfigNumbers.long(config, path) should have message
        s"Config value [$path] must be an integer in [-9223372036854775808, 9223372036854775807] but [${config.getString(path)}] provided"
    }
    the[IllegalArgumentException] thrownBy ConfigNumbers.ints(config, "fractions") should have message
      "Config value [fractions] must be an integer in [-2147483648, 2147483647] but [1.5] provided"
    an[IllegalArgumentException] should be thrownBy ConfigNumbers.ints(config, "mixed")
  }

  they should "reject missing values and values of other types" in {
    a[ConfigException.Missing] should be thrownBy ConfigNumbers.int(config, "missing")
    a[ConfigException.Missing] should be thrownBy ConfigNumbers.long(config, "missing")
    a[ConfigException.Missing] should be thrownBy ConfigNumbers.ints(config, "missing")
    a[ConfigException.WrongType] should be thrownBy ConfigNumbers.int(config, "nested")
    a[ConfigException.WrongType] should be thrownBy ConfigNumbers.ints(config, "small")
  }
}
