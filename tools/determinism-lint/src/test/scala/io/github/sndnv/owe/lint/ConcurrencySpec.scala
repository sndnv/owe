package io.github.sndnv.owe.lint

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.quoted.Expr
import scala.quoted.Quotes

class ConcurrencySpec extends AnyFlatSpec with Matchers {
  "A Concurrency wart" should "reject scala.concurrent" in {
    errors('{ scala.concurrent.Future.unit }) shouldBe rejected
  }

  it should "reject java.util.concurrent" in {
    errors('{ java.util.concurrent.Executors.newSingleThreadExecutor() }) shouldBe rejected
  }

  it should "reject threads" in {
    errors('{ new Thread() }) shouldBe rejected
    errors('{ Thread.currentThread() }) shouldBe rejected
  }

  it should "reject thread locals" in {
    errors('{ new ThreadLocal[Int]() }) shouldBe rejected
  }

  it should "reject synchronized blocks" in {
    errors('{ "lock".synchronized(1) }) shouldBe rejected
  }

  it should "reject timers and cleaners" in {
    errors('{ new java.util.Timer() }) shouldBe rejected
    errors('{ java.lang.ref.Cleaner.create() }) shouldBe rejected
  }

  it should "reject parallel operations" in {
    errors('{ java.util.List.of(1).parallelStream() }) shouldBe rejected
    errors('{ java.util.Arrays.parallelSort(Array(1)) }) shouldBe rejected
  }

  it should "reject concurrent collections" in {
    errors('{ scala.collection.concurrent.TrieMap.empty[Int, Int] }) shouldBe rejected
  }

  it should "allow sequential code" in {
    errors('{ List(1).map(_ + 1) }) shouldBe empty
  }

  private def errors(code: Quotes ?=> Expr[Any]): List[String] =
    WartCheck.errors(Concurrency)(code)

  private val rejected = WartCheck.rejection(Concurrency)
}
