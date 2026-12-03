package io.github.sndnv.owe.runtime.observability

import io.github.sndnv.owe.api.core.SpaceId
import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.log.LogLevel
import io.github.sndnv.owe.simulation.log.LogSink

final class SystemLoggerSink(logger: System.Logger = System.getLogger("owe.simulation")) extends LogSink {
  override def enabled(level: LogLevel): Boolean = logger.isLoggable(systemLevel(level))

  override def write(level: LogLevel, tick: Tick, space: SpaceId, entity: EntityId, message: String): Unit = {
    val source = if (entity.isEmpty) "-" else entity.value.toString
    logger.log(systemLevel(level), s"tick=${tick.value} space=${space.value} entity=$source $message")
  }

  private def systemLevel(level: LogLevel): System.Logger.Level =
    level match {
      case LogLevel.Trace   => System.Logger.Level.TRACE
      case LogLevel.Debug   => System.Logger.Level.DEBUG
      case LogLevel.Info    => System.Logger.Level.INFO
      case LogLevel.Warning => System.Logger.Level.WARNING
      case LogLevel.Error   => System.Logger.Level.ERROR
    }
}
