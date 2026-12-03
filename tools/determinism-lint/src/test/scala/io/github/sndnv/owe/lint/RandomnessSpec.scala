package io.github.sndnv.owe.lint

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.quoted.Expr
import scala.quoted.Quotes

class RandomnessSpec extends AnyFlatSpec with Matchers {
  "A Randomness wart" should "reject scala.util.Random" in {
    errors('{ scala.util.Random.nextInt() }) shouldBe rejected
  }

  it should "reject java.util.Random" in {
    errors('{ new java.util.Random(1L).nextInt() }) shouldBe rejected
  }

  it should "reject subclasses of java.util.Random" in {
    errors('{ java.util.concurrent.ThreadLocalRandom.current().nextInt() }) shouldBe rejected
  }

  it should "reject other random generators" in {
    errors('{ new java.util.SplittableRandom(1L).nextInt() }) shouldBe rejected
    errors('{ new java.security.SecureRandom().nextInt() }) shouldBe rejected
    errors('{ java.util.random.RandomGenerator.getDefault() }) shouldBe rejected
    errors('{ java.util.random.RandomGeneratorFactory.all() }) shouldBe rejected
  }

  it should "reject Collections.shuffle" in {
    errors('{ java.util.Collections.shuffle(java.util.List.of(1)) }) shouldBe rejected
  }

  it should "reject Math.random" in {
    errors('{ Math.random() }) shouldBe rejected
  }

  it should "reject StrictMath.random" in {
    errors('{ StrictMath.random() }) shouldBe rejected
  }

  it should "reject scala.math.random" in {
    errors('{ scala.math.random() }) shouldBe rejected
  }

  it should "reject UUID.randomUUID" in {
    errors('{ java.util.UUID.randomUUID() }) shouldBe rejected
  }

  it should "allow deterministic code" in {
    errors('{ List(3, 1, 2).sorted }) shouldBe empty
  }

  private def errors(code: Quotes ?=> Expr[Any]): List[String] =
    WartCheck.errors(Randomness)(code)

  private val rejected = WartCheck.rejection(Randomness)
}
