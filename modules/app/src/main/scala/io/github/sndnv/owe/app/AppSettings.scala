package io.github.sndnv.owe.app

import com.typesafe.config.Config
import io.github.sndnv.owe.runtime.loop.TickLoop
import io.github.sndnv.owe.runtime.session.SessionHub
import io.github.sndnv.owe.simulation.SimulationSettings
import io.github.sndnv.owe.transport.ws.WebSocketServer

import java.util.Locale
import scala.concurrent.duration.FiniteDuration
import scala.jdk.CollectionConverters.*
import scala.jdk.DurationConverters.JavaDurationOps

final case class AppSettings(
  module: AppSettings.Module,
  scenario: AppSettings.Scenario,
  simulation: SimulationSettings,
  loop: TickLoop.Settings,
  heavyMode: Option[Long],
  session: SessionHub.Settings,
  server: WebSocketServer.Settings,
  capabilities: Set[SessionHub.Capability]
)

object AppSettings {
  def apply(config: Config): AppSettings = {
    val server = config.getConfig("server")
    AppSettings(
      module = Module(config.getConfig("module")),
      scenario = Scenario(config.getConfig("scenario")),
      simulation = simulation(config.getConfig("simulation")),
      loop = loop(config.getConfig("loop")),
      heavyMode = heavyMode(config.getConfig("heavy-mode")),
      session = session(config.getConfig("session")),
      server = WebSocketServer.Settings(
        host = server.getString("host"),
        allowedHosts = server.getStringList("allowed-hosts").asScala.toVector,
        port = server.getInt("port"),
        idleTimeout = duration(config = server, path = "idle-timeout"),
        resources = server.getString("resources"),
        maxOutgoingFrames = server.getInt("max-outgoing-frames")
      ),
      capabilities = server.getStringList("capabilities").asScala.map(capability).toSet
    )
  }

  final case class Module(id: String, overrides: Seq[String])

  object Module {
    def apply(config: Config): Module =
      Module(id = config.getString("id"), overrides = config.getStringList("overrides").asScala.toVector)
  }

  enum Scenario {
    case Resource(path: String)
    case File(path: String)
  }

  object Scenario {
    def apply(config: Config): Scenario = {
      val path = config.getString("path")
      config.getString("source") match {
        case "resource" => Scenario.Resource(path)
        case "file"     => Scenario.File(path)
        case other      => throw IllegalArgumentException(s"Scenario source must be [resource] or [file] but [$other] provided")
      }
    }
  }

  private val Capabilities: Vector[(String, SessionHub.Capability)] =
    SessionHub.Capability.values.toVector.map(value => value.toString.toLowerCase(Locale.ROOT) -> value)

  private def simulation(config: Config): SimulationSettings =
    SimulationSettings(
      partitions = config.getInt("partitions"),
      wheelSize = config.getInt("wheel-size"),
      initialCapacity = config.getInt("initial-capacity")
    )

  private def loop(config: Config): TickLoop.Settings =
    TickLoop.Settings(
      tickDuration = duration(config = config, path = "tick-duration"),
      latency = config.getLong("latency"),
      maxCatchUp = config.getInt("max-catch-up")
    )

  private def heavyMode(config: Config): Option[Long] =
    Option.when(config.getBoolean("enabled"))(config.getLong("interval"))

  private def session(config: Config): SessionHub.Settings =
    SessionHub.Settings(window = config.getInt("window"), maxRate = config.getInt("max-rate"))

  private def duration(config: Config, path: String): FiniteDuration =
    config.getDuration(path).toScala

  private def capability(name: String): SessionHub.Capability =
    Capabilities
      .collectFirst { case (`name`, value) => value }
      .getOrElse(
        throw IllegalArgumentException(
          s"Capability must be one of [${Capabilities.map(_._1).mkString(", ")}] but [$name] provided"
        )
      )
}
