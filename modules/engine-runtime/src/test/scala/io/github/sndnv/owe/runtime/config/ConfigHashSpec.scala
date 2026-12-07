package io.github.sndnv.owe.runtime.config

import com.typesafe.config.ConfigFactory
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.nio.charset.StandardCharsets
import java.security.MessageDigest
import java.util.HexFormat

class ConfigHashSpec extends AnyFlatSpec with Matchers {
  "A ConfigHash" should "be the SHA-256 digest of the config's concise rendering" in {
    ConfigHash.of(ConfigFactory.parseString("b { d = x, c = [2, 1] }, a = 1")).toByteArray shouldBe
      MessageDigest.getInstance("SHA-256").digest("""{"a":1,"b":{"c":[2,1],"d":"x"}}""".getBytes(StandardCharsets.UTF_8))
  }

  it should "be equal for configs that differ only in key order, separators, paths and comments" in {
    val first = ConfigFactory.parseString(
      """a = 1
        |b {
        |  c = [1, 2]
        |  d = "x"
        |  e { f = true }
        |}
        |""".stripMargin
    )
    val second = ConfigFactory.parseString(
      """# settings
        |b.e.f: true
        |b.d: x
        |b.c: [1, 2] // list
        |a: 1
        |""".stripMargin
    )

    ConfigHash.of(first) shouldBe ConfigHash.of(second)
  }

  it should "differ for other values or list orders" in {
    val base = ConfigHash.of(ConfigFactory.parseString("a = 1, b = [1, 2]"))

    ConfigHash.of(ConfigFactory.parseString("a = 2, b = [1, 2]")) should not be base
    ConfigHash.of(ConfigFactory.parseString("a = 1, b = [2, 1]")) should not be base
    ConfigHash.of(ConfigFactory.parseString("a = 1, b = [1, 2], c = 0")) should not be base
  }

  it should "hash empty configs like no config at all" in {
    ConfigHash.of(ConfigFactory.empty()) shouldBe ConfigHash.Empty
    ConfigHash.of(ConfigFactory.parseString("")) shouldBe ConfigHash.Empty
    HexFormat.of().formatHex(ConfigHash.Empty.toByteArray) shouldBe
      "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"
  }
}
