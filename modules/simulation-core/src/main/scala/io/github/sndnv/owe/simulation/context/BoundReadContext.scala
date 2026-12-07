package io.github.sndnv.owe.simulation.context

import io.github.sndnv.owe.api.core.SpaceId
import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.simulation.log.LogSink
import io.github.sndnv.owe.simulation.map.SpaceTiles
import io.github.sndnv.owe.simulation.store.EntityStore

private[simulation] final class BoundReadContext(
  store: EntityStore,
  viewSpace: SpaceId,
  spaceTiles: Option[SpaceTiles],
  sink: LogSink
) extends BoundSystemView(store = store, boundSpace = viewSpace, tiles = spaceTiles, sink = sink) {
  def bind(tick: Tick): Unit =
    bindTo(tick)
}
