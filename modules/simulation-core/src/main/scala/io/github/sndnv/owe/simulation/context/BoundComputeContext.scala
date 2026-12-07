package io.github.sndnv.owe.simulation.context

import io.github.sndnv.owe.api.core.SpaceId
import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.random.RandomPurpose
import io.github.sndnv.owe.api.random.RandomStream
import io.github.sndnv.owe.api.system.SystemView
import io.github.sndnv.owe.simulation.log.LogSink
import io.github.sndnv.owe.simulation.map.SpaceTiles
import io.github.sndnv.owe.simulation.random.RandomStreams
import io.github.sndnv.owe.simulation.store.EntityStore

private[simulation] final class BoundComputeContext(
  store: EntityStore,
  systemSpace: SpaceId,
  spaceTiles: Option[SpaceTiles],
  seed: Long,
  purposes: Seq[RandomPurpose],
  sink: LogSink
) extends BoundSystemView(store = store, boundSpace = systemSpace, tiles = spaceTiles, sink = sink)
    with SystemView.Compute {
  private val streams: RandomStreams = RandomStreams(seed, purposes)

  def bind(tick: Tick, systemIndex: Int): Unit = {
    bindTo(tick)
    streams.reset(
      tick = tick,
      subject = (systemSpace.value.toLong << 32) | systemIndex.toLong,
      stage = BoundComputeContext.Stage
    )
  }

  override def random(purpose: RandomPurpose): RandomStream = {
    requireBound()
    streams.get(purpose)
  }
}

private[simulation] object BoundComputeContext {
  val Stage: Int = 2
}
