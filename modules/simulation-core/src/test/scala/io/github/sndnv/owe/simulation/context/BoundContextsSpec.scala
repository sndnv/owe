package io.github.sndnv.owe.simulation.context

import io.github.sndnv.owe.api.core.SpaceId
import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.random.RandomPurpose
import io.github.sndnv.owe.simulation.log.LogSink
import io.github.sndnv.owe.simulation.random.PhiloxRandomStream
import io.github.sndnv.owe.simulation.store.EntityStore
import io.github.sndnv.owe.simulation.store.EntityTypeRegistry
import io.github.sndnv.owe.simulation.store.TestEntityTypes
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class BoundContextsSpec extends AnyFlatSpec with Matchers {
  "A BoundUpdateContext" should "reject use before it is first bound" in {
    an[IllegalStateException] should be thrownBy BoundUpdateContext(store, seed = 1L, purposes = Seq.empty, LogSink.Silent).self
  }

  "A BoundSpawnContext" should "reject use before it is first bound" in {
    an[IllegalStateException] should be thrownBy BoundSpawnContext(store).self
  }

  "A BoundComputeContext" should "reject use before it is first bound" in {
    an[IllegalStateException] should be thrownBy BoundComputeContext(
      store,
      SpaceId(0),
      seed = 1L,
      purposes = Seq.empty,
      LogSink.Silent
    ).tick
  }

  it should "give each space its own random streams" in {
    def draw(space: SpaceId): Long = {
      val context = BoundComputeContext(store, space, seed = 1L, purposes = Seq(purpose), LogSink.Silent)
      context.bind(Tick(3L), systemIndex = 2)
      context.random(purpose).nextLong()
    }

    draw(SpaceId(0)) should not be draw(SpaceId(1))
    draw(SpaceId(1)) shouldBe draw(SpaceId(1))
    draw(SpaceId(1)) shouldBe PhiloxRandomStream(seed = 1L, Tick(3L), (1L << 32) | 2L, BoundComputeContext.Stage, purpose)
      .nextLong()
  }

  private val purpose = RandomPurpose("test.purpose")

  private val store = EntityStore(EntityTypeRegistry(TestEntityTypes.all), initialCapacity = 1)
}
