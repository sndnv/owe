package io.github.sndnv.owe.lint

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.quoted.Expr
import scala.quoted.Quotes

class HashOrderedCollectionsSpec extends AnyFlatSpec with Matchers {
  "A HashOrderedCollections wart" should "reject default maps and sets" in {
    errors('{ Map(1 -> 2) }) shouldBe rejected
    errors('{ Set(1) }) shouldBe rejected
  }

  it should "reject operations that produce hash-ordered collections" in {
    errors('{ List(1).toSet }) shouldBe rejected
    errors('{ List(1).groupBy(_ % 2) }) shouldBe rejected
  }

  it should "reject mutable hash collections" in {
    errors('{ scala.collection.mutable.HashMap.empty[Int, Int] }) shouldBe rejected
  }

  it should "reject Java hash collections" in {
    errors('{ new java.util.HashMap[Int, Int]() }) shouldBe rejected
    errors('{ new java.util.HashSet[Int]() }) shouldBe rejected
  }

  it should "reject values typed as Java map and set interfaces" in {
    errors('{ java.util.Collections.emptySet[Int]() }) shouldBe rejected
    errors('{ java.util.Collections.emptyMap[Int, Int]() }) shouldBe rejected
  }

  it should "reject hash-ordered parameters" in {
    errors('{ (values: Map[Int, Int]) => values.size }) shouldBe rejected
  }

  it should "reject identity hash codes" in {
    errors('{ System.identityHashCode("x") }) shouldBe rejected
  }

  it should "allow sorted collections" in {
    errors('{ scala.collection.immutable.TreeMap(1 -> 2) }) shouldBe empty
    errors('{ scala.collection.immutable.TreeSet(1) }) shouldBe empty
    errors('{ new java.util.TreeMap[Int, Int]() }) shouldBe empty
  }

  it should "allow insertion-ordered collections" in {
    errors('{ scala.collection.immutable.VectorMap(1 -> 2) }) shouldBe empty
    errors('{ scala.collection.immutable.ListMap(1 -> 2) }) shouldBe empty
    errors('{ scala.collection.immutable.ListSet(1) }) shouldBe empty
    errors('{ scala.collection.mutable.LinkedHashMap(1 -> 2) }) shouldBe empty
    errors('{ scala.collection.mutable.LinkedHashSet(1) }) shouldBe empty
    errors('{ new java.util.LinkedHashMap[Int, Int]() }) shouldBe empty
    errors('{ new java.util.LinkedHashSet[Int]() }) shouldBe empty
  }

  it should "allow null" in {
    errors('{ null }) shouldBe empty
  }

  private def errors(code: Quotes ?=> Expr[Any]): List[String] =
    WartCheck.errors(HashOrderedCollections)(code)

  private val rejected = WartCheck.rejection(HashOrderedCollections)
}
