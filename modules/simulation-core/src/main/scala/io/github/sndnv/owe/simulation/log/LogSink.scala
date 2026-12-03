package io.github.sndnv.owe.simulation.log

import io.github.sndnv.owe.api.core.SpaceId
import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.log.LogLevel

trait LogSink {
  def enabled(level: LogLevel): Boolean

  def write(level: LogLevel, tick: Tick, space: SpaceId, entity: EntityId, message: String): Unit
}

object LogSink {
  val Silent: LogSink = new LogSink {
    override def enabled(level: LogLevel): Boolean = false

    override def write(level: LogLevel, tick: Tick, space: SpaceId, entity: EntityId, message: String): Unit = ()
  }
}
