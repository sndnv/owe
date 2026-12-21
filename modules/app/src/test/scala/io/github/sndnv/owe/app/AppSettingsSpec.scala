package io.github.sndnv.owe.app

import io.github.sndnv.owe.runtime.loop.TickLoop
import io.github.sndnv.owe.runtime.session.SessionHub
import io.github.sndnv.owe.simulation.SimulationSettings
import io.github.sndnv.owe.transport.ws.WebSocketServer
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.concurrent.duration.*

class AppSettingsSpec extends AnyFlatSpec with Matchers {
  import AppSettingsSpec.settings

  "App settings" should "be read from the defaults" in {
    settings() shouldBe AppSettings(
      module = AppSettings.Module(id = "testbed-transit", overrides = Vector.empty),
      scenario = AppSettings.Scenario.Resource("owe/scenarios/testbed-transit.save"),
      simulation = SimulationSettings(partitions = 1, wheelSize = 64, initialCapacity = 1024),
      loop = TickLoop.Settings(tickDuration = 100.millis, latency = 0L, maxCatchUp = 10),
      heavyMode = None,
      session = SessionHub.Settings(window = 8, maxRate = 30),
      server = WebSocketServer.Settings(
        host = "127.0.0.1",
        allowedHosts = Vector("localhost", "127.0.0.1", "[::1]"),
        port = 8080,
        idleTimeout = 0.millis,
        resources = "owe/debug",
        maxOutgoingFrames = 1024
      ),
      capabilities = Set(
        SessionHub.Capability.Observe,
        SessionHub.Capability.Input,
        SessionHub.Capability.Control,
        SessionHub.Capability.Debug
      )
    )
  }

  they should "be read with overrides" in {
    val overridden = settings(
      """owe.app.module { id = testbed-town, overrides = ["testbed-town.parameters.home-interval = 30"] }""",
      """owe.app.scenario { source = file, path = "scenarios/town.save" }""",
      "owe.app.simulation { partitions = 2, wheel-size = 32, initial-capacity = 16 }",
      "owe.app.loop { tick-duration = 2 s, latency = 3, max-catch-up = 4 }",
      "owe.app.heavy-mode { enabled = true, interval = 25 }",
      "owe.app.session { window = 2, max-rate = 5 }",
      """owe.app.server { host = "0.0.0.0", allowed-hosts = [owe.example], port = 9000, idle-timeout = 30 s, resources = "owe/other", max-outgoing-frames = 16, capabilities = [observe, debug] }"""
    )

    overridden shouldBe AppSettings(
      module = AppSettings.Module(id = "testbed-town", overrides = Vector("testbed-town.parameters.home-interval = 30")),
      scenario = AppSettings.Scenario.File("scenarios/town.save"),
      simulation = SimulationSettings(partitions = 2, wheelSize = 32, initialCapacity = 16),
      loop = TickLoop.Settings(tickDuration = 2.seconds, latency = 3L, maxCatchUp = 4),
      heavyMode = Some(25L),
      session = SessionHub.Settings(window = 2, maxRate = 5),
      server = WebSocketServer.Settings(
        host = "0.0.0.0",
        allowedHosts = Vector("owe.example"),
        port = 9000,
        idleTimeout = 30.seconds,
        resources = "owe/other",
        maxOutgoingFrames = 16
      ),
      capabilities = Set(SessionHub.Capability.Observe, SessionHub.Capability.Debug)
    )
  }

  they should "reject unknown scenario sources and capabilities" in {
    val source = intercept[IllegalArgumentException](settings("owe.app.scenario.source = network"))
    val capability = intercept[IllegalArgumentException](settings("owe.app.server.capabilities = [observe, admin]"))

    source.getMessage shouldBe "Scenario source must be [resource] or [file] but [network] provided"
    capability.getMessage shouldBe "Capability must be one of [observe, input, control, debug] but [admin] provided"
  }
}

object AppSettingsSpec {
  def settings(overrides: String*): AppSettings =
    AppSettings(Main.config(overrides.toVector).getConfig("owe.app"))
}
