package io.github.sndnv.owe.app

import io.github.sndnv.owe.api.input.InputAction
import io.github.sndnv.owe.api.input.InputResult
import io.github.sndnv.owe.runtime.config.LoadedModule
import io.github.sndnv.owe.runtime.config.ModuleLoader
import io.github.sndnv.owe.runtime.loop.Checkpoints
import io.github.sndnv.owe.runtime.loop.LoopListener
import io.github.sndnv.owe.runtime.loop.TickLoop
import io.github.sndnv.owe.runtime.observability.SystemLoggerSink
import io.github.sndnv.owe.runtime.save.LoadedSave
import io.github.sndnv.owe.runtime.save.SaveFormat
import io.github.sndnv.owe.runtime.session.SessionHub
import io.github.sndnv.owe.runtime.text.TextFormatter
import io.github.sndnv.owe.runtime.verification.HeavyMode
import io.github.sndnv.owe.simulation.Simulation
import io.github.sndnv.owe.simulation.SimulationSettings
import io.github.sndnv.owe.transport.ws.WebSocketServer

import java.net.URI
import java.nio.file.Files
import java.nio.file.Path
import scala.util.Using

final class Application(settings: AppSettings) {
  private lazy val loaded: LoadedModule = load()

  private lazy val format: SaveFormat = SaveFormat.Current.withConfigHash(loaded.configHash)

  private lazy val simulation: SimulationSettings = settings.simulation.copy(logSink = SystemLoggerSink())

  private lazy val save: LoadedSave = format.read(bytes = scenario(), module = loaded.module, settings = simulation)

  private var thread: Option[Thread] = None

  private var prepared: Boolean = false

  private lazy val hub: SessionHub = SessionHub(
    execute = task => loop.execute(task),
    formatter = TextFormatter(module = loaded.module.id, classLoader = classOf[Application].getClassLoader),
    settings = settings.session
  )

  lazy val loop: TickLoop = TickLoop(
    initial = save.simulation,
    settings = settings.loop,
    listeners = Seq(hub, Application.FailureLog()),
    heavy = settings.heavyMode.map(interval =>
      HeavyMode(format = format, module = () => load().module, settings = simulation, interval = interval)
    ),
    checkpoints = Some(Checkpoints(format = format, module = () => load().module, settings = simulation))
  )

  private lazy val server: WebSocketServer =
    WebSocketServer(hub = hub, capabilities = settings.capabilities, settings = settings.server)

  def start(): Unit = {
    val running = loop
    val serving = server
    prepared = true
    if (save.behaviorChanged) {
      Application.Log.log(
        System.Logger.Level.WARNING,
        s"The scenario was saved with another engine behavior, module behavior or configuration of module [${settings.module.id}]; the simulation may differ from the saved one"
      )
    }
    serving.start()
    thread = Some(running.start())
    Application.Log.log(
      System.Logger.Level.INFO,
      s"Debug UI at ${Application.address(host = settings.server.host, port = server.port)}"
    )
  }

  def port: Int = server.port

  def stop(): Unit =
    if (prepared) {
      server.stop()
      loop.stop()
      thread.foreach(_.join())
    }

  private def load(): LoadedModule =
    ModuleLoader.load(factory = ModuleRegistry.factory(settings.module.id), overrides = settings.module.overrides)

  private def scenario(): Array[Byte] =
    settings.scenario match {
      case AppSettings.Scenario.Resource(path) =>
        Option(classOf[Application].getClassLoader.getResourceAsStream(path))
          .map(stream => Using.resource(stream)(_.readAllBytes()))
          .getOrElse(throw IllegalArgumentException(s"Scenario [$path] not found"))
      case AppSettings.Scenario.File(path) =>
        Files.readAllBytes(Path.of(path))
    }
}

object Application {
  val Log: System.Logger = System.getLogger("owe.app")

  def address(host: String, port: Int): String = URI("http", null, host, port, "/", null, null).toString

  final class FailureLog extends LoopListener {
    override def submitted(inputs: Seq[InputAction], results: Seq[InputResult]): Unit = ()

    override def stepped(simulation: Simulation): Unit = ()

    override def failed(error: Throwable): Unit =
      Log.log(System.Logger.Level.ERROR, "The simulation loop failed; sessions were closed", error)
  }
}
