package io.github.sndnv.owe.simulation.movement

import it.unimi.dsi.fastutil.ints.IntArrayList
import it.unimi.dsi.fastutil.ints.IntHeapPriorityQueue
import it.unimi.dsi.fastutil.longs.Long2IntRBTreeMap
import it.unimi.dsi.fastutil.longs.LongArrayList

final class Frontier {
  private val reached = LongArrayList()
  private val totals = LongArrayList()
  private val states = LongArrayList()
  private val parents = IntArrayList()
  private val best = Long2IntRBTreeMap()
  private val queue = IntHeapPriorityQueue { (first: Int, second: Int) =>
    val byTotal = totals.getLong(first).compare(totals.getLong(second))
    if (byTotal != 0) byTotal else states.getLong(first).compare(states.getLong(second))
  }

  best.defaultReturnValue(Frontier.Empty)

  def push(state: Long, cost: Long, estimate: Long, parent: Int): Boolean = {
    val previous = best.get(state)
    val improves = previous == Frontier.Empty || cost < reached.getLong(previous)
    if (improves) {
      val entry = states.size
      reached.add(cost)
      totals.add(cost + estimate)
      states.add(state)
      parents.add(parent)
      best.put(state, entry)
      queue.enqueue(entry)
    }
    improves
  }

  def next(limit: Long): Int = {
    var entry = Frontier.Empty
    while (entry == Frontier.Empty && !queue.isEmpty && totals.getLong(queue.firstInt()) <= limit) {
      val candidate = queue.dequeueInt()
      if (best.get(states.getLong(candidate)) == candidate) entry = candidate
    }
    entry
  }

  def costOf(entry: Int): Long =
    reached.getLong(entry)

  def stateOf(entry: Int): Long =
    states.getLong(entry)

  def entryOf(state: Long): Int =
    best.get(state)

  def chainTo(entry: Int): Vector[Int] =
    Iterator.iterate(entry)(parents.getInt).takeWhile(_ != Frontier.Empty).toVector.reverse
}

object Frontier {
  val Empty: Int = -1
}
