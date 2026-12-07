package io.github.sndnv.owe.simulation.context

import io.github.sndnv.owe.api.core.SpaceId
import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.entity.EntityContext
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.random.RandomPurpose
import io.github.sndnv.owe.simulation.log.LogSink
import io.github.sndnv.owe.simulation.map.SpaceTiles
import io.github.sndnv.owe.simulation.store.EntityStore
import io.github.sndnv.owe.simulation.tick.Outbox

private[simulation] final class BoundReceiveContext(
  store: EntityStore,
  spaceTiles: Option[SpaceTiles],
  seed: Long,
  purposes: Seq[RandomPurpose],
  sink: LogSink
) extends BoundEntityContext(
      store = store,
      tiles = spaceTiles,
      seed = seed,
      stage = BoundReceiveContext.Stage,
      purposes = purposes,
      sink = sink
    )
    with EntityContext.Receive {
  def bind(self: EntityId, tick: Tick, space: SpaceId, outbox: Outbox): Unit =
    bindTo(self = self, tick = tick, space = space, outbox = outbox)
}

private[simulation] object BoundReceiveContext {
  val Stage: Int = 1
}
