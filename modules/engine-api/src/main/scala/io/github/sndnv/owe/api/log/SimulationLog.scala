package io.github.sndnv.owe.api.log

trait SimulationLog {
  protected def enabled(level: LogLevel): Boolean

  protected def write(level: LogLevel, message: String): Unit

  inline def trace(inline message: String): Unit = if (enabled(LogLevel.Trace)) write(LogLevel.Trace, message)

  inline def debug(inline message: String): Unit = if (enabled(LogLevel.Debug)) write(LogLevel.Debug, message)

  inline def info(inline message: String): Unit = if (enabled(LogLevel.Info)) write(LogLevel.Info, message)

  inline def warning(inline message: String): Unit = if (enabled(LogLevel.Warning)) write(LogLevel.Warning, message)

  inline def error(inline message: String): Unit = if (enabled(LogLevel.Error)) write(LogLevel.Error, message)
}
