package io.github.sndnv.owe.bench

import org.openjdk.jmh.annotations.Benchmark
import org.openjdk.jmh.annotations.Scope
import org.openjdk.jmh.annotations.State

@State(Scope.Benchmark)
class ArraySumBenchmark {
  private val values: Array[Int] = Array.tabulate(1024)(identity)

  @Benchmark
  def sum(): Int = values.sum
}
