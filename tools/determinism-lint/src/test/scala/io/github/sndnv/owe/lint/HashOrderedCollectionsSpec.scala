package io.github.sndnv.owe.lint

import it.unimi.dsi.fastutil.ints.IntHeapPriorityQueue
import it.unimi.dsi.fastutil.ints.IntOpenHashSet
import it.unimi.dsi.fastutil.longs.Long2IntRBTreeMap
import it.unimi.dsi.fastutil.longs.Long2LongOpenHashMap
import it.unimi.dsi.fastutil.longs.LongArrayList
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

  it should "reject fastutil hash collections" in {
    errors('{ new IntOpenHashSet() }) shouldBe rejected
    errors('{ new Long2LongOpenHashMap() }) shouldBe rejected
  }

  it should "allow fastutil sorted maps, heaps and lists" in {
    errors('{ new Long2IntRBTreeMap() }) shouldBe empty
    errors('{ new IntHeapPriorityQueue() }) shouldBe empty
    errors('{ new LongArrayList() }) shouldBe empty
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
