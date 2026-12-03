package io.github.sndnv.owe.simulation.scheduling

import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.entity.WakeRequest
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.mutable
import scala.util.Random

class SchedulerSpec extends AnyFlatSpec with Matchers {
  "A Scheduler" should "activate entities exactly at their requested tick" in {
    val scheduler = createScheduler()

    scheduler.request(first, WakeRequest.at(Tick(2L)))

    activeAt(scheduler, 0L) shouldBe empty
    activeAt(scheduler, 1L) shouldBe empty
    activeAt(scheduler, 2L) shouldBe List(first)
    activeAt(scheduler, 3L) shouldBe empty
  }

  it should "activate entities scheduled further ahead than its wheel size" in {
    val scheduler = createScheduler()

    scheduler.request(first, WakeRequest.at(Tick(9L)))
    scheduler.request(second, WakeRequest.at(Tick(5L)))

    activations(scheduler, until = 12L) shouldBe Map(5L -> List(second), 9L -> List(first))
  }

  it should "order active entities by index, regardless of request order and generation" in {
    val scheduler = createScheduler()
    val later = EntityId(index = 7, generation = 0)
    val reused = EntityId(index = 3, generation = 5)

    scheduler.request(later, WakeRequest.at(Tick(1L)))
    scheduler.request(second, WakeRequest.at(Tick(1L)))
    scheduler.request(reused, WakeRequest.at(Tick(1L)))
    scheduler.request(first, WakeRequest.at(Tick(1L)))

    activations(scheduler, until = 2L) shouldBe Map(1L -> List(first, second, reused, later))
  }

  it should "replace earlier requests with later ones" in {
    val scheduler = createScheduler()

    scheduler.request(first, WakeRequest.at(Tick(3L)))
    scheduler.request(first, WakeRequest.at(Tick(6L)))
    scheduler.request(second, WakeRequest.at(Tick(6L)))
    scheduler.request(second, WakeRequest.at(Tick(2L)))

    activations(scheduler, until = 10L) shouldBe Map(2L -> List(second), 6L -> List(first))
  }

  it should "activate entities once when the same tick is requested repeatedly" in {
    val scheduler = createScheduler()

    scheduler.request(first, WakeRequest.at(Tick(2L)))
    scheduler.request(first, WakeRequest.at(Tick(2L)))
    scheduler.request(second, WakeRequest.at(Tick(6L)))
    scheduler.request(second, WakeRequest.OnMessage)
    scheduler.request(second, WakeRequest.at(Tick(6L)))

    activations(scheduler, until = 12L) shouldBe Map(2L -> List(first), 6L -> List(second))
  }

  it should "not activate sleeping entities" in {
    val scheduler = createScheduler()

    scheduler.request(first, WakeRequest.at(Tick(2L)))
    scheduler.request(first, WakeRequest.OnMessage)
    scheduler.request(second, WakeRequest.at(Tick(3L)))
    scheduler.request(second, WakeRequest.Never)

    activations(scheduler, until = 10L) shouldBe empty
  }

  it should "activate notified entities on the next activation" in {
    val scheduler = createScheduler()

    scheduler.request(first, WakeRequest.OnMessage)
    activeAt(scheduler, 0L) shouldBe empty

    scheduler.notify(first)
    scheduler.notify(second)
    scheduler.notify(first)

    activeAt(scheduler, 1L) shouldBe List(first, second)
    activeAt(scheduler, 2L) shouldBe empty
  }

  it should "activate entities once when they are both notified and due" in {
    val scheduler = createScheduler()

    scheduler.request(first, WakeRequest.at(Tick(1L)))
    activeAt(scheduler, 0L) shouldBe empty

    scheduler.notify(first)

    activeAt(scheduler, 1L) shouldBe List(first)
  }

  it should "drop the requests and notifications of cancelled entities" in {
    val scheduler = createScheduler()

    scheduler.request(first, WakeRequest.at(Tick(2L)))
    scheduler.notify(second)
    scheduler.cancel(first)
    scheduler.cancel(second)
    scheduler.cancel(EntityId(index = 3, generation = 0))
    scheduler.cancel(EntityId(index = 100, generation = 0))

    activations(scheduler, until = 10L) shouldBe empty
  }

  it should "ignore cancelling indices at its capacity" in {
    val scheduler = createScheduler()

    scheduler.cancel(EntityId(index = 2, generation = 0))

    activations(scheduler, until = 10L) shouldBe empty
  }

  it should "not activate reused indices for the requests of their previous entities" in {
    val scheduler = createScheduler()
    val reused = EntityId(index = first.index, generation = first.generation + 1)

    scheduler.request(first, WakeRequest.at(Tick(2L)))
    scheduler.notify(first)
    scheduler.cancel(first)
    scheduler.request(reused, WakeRequest.at(Tick(6L)))

    activations(scheduler, until = 10L) shouldBe Map(6L -> List(reused))
  }

  it should "not activate reused indices for requests of their previous entities at the same tick" in {
    val scheduler = createScheduler()
    val reused = EntityId(index = first.index, generation = first.generation + 1)

    scheduler.request(first, WakeRequest.at(Tick(2L)))
    scheduler.cancel(first)
    scheduler.request(reused, WakeRequest.at(Tick(2L)))

    activations(scheduler, until = 4L) shouldBe Map(2L -> List(reused))
  }

  it should "start at the provided tick" in {
    val scheduler = Scheduler(wheelSize = 4, start = Tick(100L), initialCapacity = 2)

    scheduler.request(first, WakeRequest.at(Tick(100L)))

    scheduler.activate(Tick(100L)).size shouldBe 1
    an[IllegalArgumentException] should be thrownBy scheduler.request(second, WakeRequest.at(Tick(100L)))
  }

  it should "grow past its initial capacities" in {
    val scheduler = Scheduler(wheelSize = 2, start = Tick(0L), initialCapacity = 1)
    val ids = (0 until 10).map(index => EntityId(index = index * 3, generation = 0)).toList

    ids.foreach(scheduler.request(_, WakeRequest.at(Tick(4L))))
    ids.foreach(scheduler.notify)

    activations(scheduler, until = 5L) shouldBe Map(0L -> ids, 4L -> ids)
  }

  it should "reuse its active set between activations" in {
    val scheduler = createScheduler()

    scheduler.notify(first)
    val active = scheduler.activate(Tick(0L))

    active.size shouldBe 1
    scheduler.activate(Tick(1L)) should be theSameInstanceAs active
    active.size shouldBe 0
  }

  it should "reject requests for past ticks" in {
    val scheduler = createScheduler()
    activeAt(scheduler, 0L) shouldBe empty

    an[IllegalArgumentException] should be thrownBy scheduler.request(first, WakeRequest.at(Tick(0L)))
  }

  it should "reject non-consecutive activations" in {
    val scheduler = createScheduler()

    an[IllegalArgumentException] should be thrownBy scheduler.activate(Tick(1L))
  }

  it should "reject the empty entity ID" in {
    an[IllegalArgumentException] should be thrownBy createScheduler().notify(EntityId.Empty)
  }

  it should "reject entities whose index is owned by another entity" in {
    val scheduler = createScheduler()

    scheduler.notify(first)

    an[IllegalArgumentException] should be thrownBy scheduler.notify(EntityId(index = first.index, generation = 1))
  }

  it should "reject invalid wheel sizes and capacities" in {
    an[IllegalArgumentException] should be thrownBy Scheduler(wheelSize = 0, start = Tick(0L), initialCapacity = 1)
    an[IllegalArgumentException] should be thrownBy Scheduler(wheelSize = 6, start = Tick(0L), initialCapacity = 1)
    an[IllegalArgumentException] should be thrownBy Scheduler(wheelSize = 4, start = Tick(0L), initialCapacity = 0)
  }

  it should "match a reference model over random operations" in {
    val random = new Random(42L)
    val scheduler = Scheduler(wheelSize = 8, start = Tick(0L), initialCapacity = 4)
    val generations = Array.fill(20)(0)
    val alive = Array.fill(20)(true)
    val scheduled = mutable.TreeMap.empty[Int, Long]
    val notified = mutable.TreeSet.empty[Int]
    val mismatches = mutable.ListBuffer.empty[(Long, List[EntityId], List[EntityId])]
    var activeTotal = 0

    (0L until 500L).foreach { tick =>
      val due = scheduled.filter(_._2 == tick).keySet
      val expected = (due ++ notified).toList.sorted.map(index => EntityId(index = index, generation = generations(index)))
      val actual = activeAt(scheduler, tick)

      if (actual != expected) mismatches += ((tick, actual, expected))
      activeTotal += actual.size
      due.foreach(scheduled.remove)
      notified.clear()

      (0 until 20).foreach { _ =>
        val index = random.nextInt(20)
        val id = EntityId(index = index, generation = generations(index))
        if (alive(index))
          random.nextInt(6) match {
            case 0 | 1 =>
              val target = tick + 1L + random.nextInt(24).toLong
              scheduler.request(id, WakeRequest.at(Tick(target)))
              scheduled.update(index, target)
            case 2 =>
              scheduler.request(id, if (random.nextBoolean()) WakeRequest.OnMessage else WakeRequest.Never)
              scheduled.remove(index)
            case 3 | 4 =>
              scheduler.notify(id)
              notified.add(index)
            case _ =>
              scheduler.cancel(id)
              alive(index) = false
              scheduled.remove(index)
              notified.remove(index)
          }
        else {
          generations(index) += 1
          alive(index) = true
        }
      }
    }

    mismatches shouldBe empty
    activeTotal should be > 2000
  }

  private val first = EntityId(index = 1, generation = 0)
  private val second = EntityId(index = 2, generation = 0)

  private def createScheduler(): Scheduler = Scheduler(wheelSize = 4, start = Tick(0L), initialCapacity = 2)

  private def activeAt(scheduler: Scheduler, tick: Long): List[EntityId] = {
    val active = scheduler.activate(Tick(tick))
    (0 until active.size).map(active(_)).toList
  }

  private def activations(scheduler: Scheduler, until: Long): Map[Long, List[EntityId]] =
    (0L until until).map(tick => tick -> activeAt(scheduler, tick)).filter(_._2.nonEmpty).toMap
}
