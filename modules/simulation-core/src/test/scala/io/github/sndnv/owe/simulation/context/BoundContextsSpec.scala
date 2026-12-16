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
    an[IllegalStateException] should be thrownBy BoundUpdateContext(
      store = store,
      spaceTiles = None,
      seed = 1L,
      purposes = Seq.empty,
      sink = LogSink.Silent
    ).self
  }

  "A BoundSpawnContext" should "reject use before it is first bound" in {
    an[IllegalStateException] should be thrownBy BoundSpawnContext(store = store, spaceTiles = None).self
  }

  "A BoundComputeContext" should "reject use before it is first bound" in {
    an[IllegalStateException] should be thrownBy BoundComputeContext(
      store = store,
      systemSpace = SpaceId(0),
      spaceTiles = None,
      seed = 1L,
      purposes = Seq.empty,
      sink = LogSink.Silent
    ).tick
  }

  it should "give each space its own random streams" in {
    def draw(space: SpaceId): Long = {
      val context = BoundComputeContext(
        store = store,
        systemSpace = space,
        spaceTiles = None,
        seed = 1L,
        purposes = Seq(purpose),
        sink = LogSink.Silent
      )
      context.bind(Tick(3L), systemIndex = 2)
      context.random(purpose).nextLong()
    }

    draw(SpaceId(0)) should not be draw(SpaceId(1))
    draw(SpaceId(1)) shouldBe draw(SpaceId(1))
    draw(SpaceId(1)) shouldBe PhiloxRandomStream(
      seed = 1L,
      tick = Tick(3L),
      subject = (1L << 32) | 2L,
      stage = BoundComputeContext.Stage,
      purpose = purpose
    ).nextLong()
  }

  private val purpose = RandomPurpose("test.purpose")

  private val store = EntityStore(EntityTypeRegistry(TestEntityTypes.all), initialCapacity = 1)
}
