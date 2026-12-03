package io.github.sndnv.owe.lint

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.quoted.Expr
import scala.quoted.Quotes

class HostEnvironmentSpec extends AnyFlatSpec with Matchers {
  "A HostEnvironment wart" should "reject hardware details" in {
    errors('{ Runtime.getRuntime.availableProcessors() }) shouldBe rejected
    errors('{ Runtime.getRuntime.maxMemory() }) shouldBe rejected
    errors('{ Runtime.getRuntime.freeMemory() }) shouldBe rejected
    errors('{ Runtime.getRuntime.totalMemory() }) shouldBe rejected
  }

  it should "reject environment variables and system properties" in {
    errors('{ System.getenv("x") }) shouldBe rejected
    errors('{ System.getProperty("x") }) shouldBe rejected
    errors('{ System.getProperties() }) shouldBe rejected
    errors('{ System.lineSeparator() }) shouldBe rejected
    errors('{ sys.env }) shouldBe rejected
    errors('{ sys.props }) shouldBe rejected
    errors('{ scala.util.Properties.lineSeparator }) shouldBe rejected
  }

  it should "reject default locales, time zones and charsets" in {
    errors('{ java.util.Locale.getDefault() }) shouldBe rejected
    errors('{ java.util.TimeZone.getDefault() }) shouldBe rejected
    errors('{ java.time.ZoneId.systemDefault() }) shouldBe rejected
    errors('{ java.nio.charset.Charset.defaultCharset() }) shouldBe rejected
  }

  it should "allow fixed locales and time zones" in {
    errors('{ java.util.Locale.ROOT }) shouldBe empty
    errors('{ java.time.ZoneOffset.UTC }) shouldBe empty
  }

  private def errors(code: Quotes ?=> Expr[Any]): List[String] =
    WartCheck.errors(HostEnvironment)(code)

  private val rejected = WartCheck.rejection(HostEnvironment)
}
