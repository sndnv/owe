package io.github.sndnv.owe.lint

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.quoted.Expr
import scala.quoted.Quotes

class InputOutputSpec extends AnyFlatSpec with Matchers {
  "An InputOutput wart" should "reject console output" in {
    errors('{ print("x") }) shouldBe rejected
    errors('{ println("x") }) shouldBe rejected
    errors('{ printf("x") }) shouldBe rejected
    errors('{ Console.println("x") }) shouldBe rejected
  }

  it should "reject standard streams and the console" in {
    errors('{ System.in }) shouldBe rejected
    errors('{ System.out }) shouldBe rejected
    errors('{ System.err }) shouldBe rejected
    errors('{ System.console() }) shouldBe rejected
  }

  it should "reject logging" in {
    errors('{ System.getLogger("x") }) shouldBe rejected
    errors('{ java.util.logging.Logger.getGlobal() }) shouldBe rejected
  }

  it should "reject file, network and native APIs" in {
    errors('{ new java.io.File("x") }) shouldBe rejected
    errors('{ java.nio.file.Path.of("x") }) shouldBe rejected
    errors('{ java.net.URI.create("x") }) shouldBe rejected
    errors('{ scala.io.Source.fromString("x") }) shouldBe rejected
    errors('{ new java.util.zip.CRC32() }) shouldBe rejected
    errors('{ new java.util.jar.Manifest() }) shouldBe rejected
    errors('{ java.lang.foreign.Arena.global() }) shouldBe rejected
  }

  it should "reject processes" in {
    errors('{ scala.sys.process.Process("x") }) shouldBe rejected
    errors('{ new ProcessBuilder("x") }) shouldBe rejected
    errors('{ Runtime.getRuntime.exec(Array("x")) }) shouldBe rejected
  }

  it should "allow code without I/O" in {
    errors('{ "x".length }) shouldBe empty
  }

  private def errors(code: Quotes ?=> Expr[Any]): List[String] =
    WartCheck.errors(InputOutput)(code)

  private val rejected = WartCheck.rejection(InputOutput)
}
