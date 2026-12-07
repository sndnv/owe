package io.github.sndnv.owe.api.system

import io.github.sndnv.owe.api.core.Tick
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class SimulationSystemSpec extends AnyFlatSpec with Matchers {
  import SimulationSystemSpec.TestSystem

  "A SimulationSystem" should "be due on ticks matching its cadence and offset" in {
    val system = TestSystem(systemCadence = 5L, systemOffset = 2L)

    (0L until 13L).filter(tick => system.isDue(Tick(tick))) shouldBe List(2L, 7L, 12L)
  }

  it should "be due on every tick with a cadence of one" in {
    val system = TestSystem(systemCadence = 1L, systemOffset = 0L)

    (0L until 3L).forall(tick => system.isDue(Tick(tick))) shouldBe true
  }

  it should "reject non-positive cadences" in {
    an[IllegalArgumentException] should be thrownBy TestSystem(systemCadence = 0L, systemOffset = 0L)
  }

  it should "reject offsets outside of its cadence" in {
    an[IllegalArgumentException] should be thrownBy TestSystem(systemCadence = 5L, systemOffset = -1L)
    an[IllegalArgumentException] should be thrownBy TestSystem(systemCadence = 5L, systemOffset = 5L)
  }
}

object SimulationSystemSpec {
  final class TestSystem(systemCadence: Long, systemOffset: Long)
      extends SimulationSystem[Unit](
        name = "test.system",
        stage = SystemStage.End,
        cadence = systemCadence,
        offset = systemOffset
      ) {
    override def compute(context: SystemView.Compute): Unit = ()

    override def commit(context: SystemView.Commit, result: Unit): Unit = ()
  }
}
