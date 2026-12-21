package io.github.sndnv.owe.transport.ws

import io.github.sndnv.owe.runtime.session.SessionHub
import org.eclipse.jetty.http.HttpHeader
import org.eclipse.jetty.http.HttpStatus
import org.eclipse.jetty.http.HttpURI
import org.eclipse.jetty.server.Request
import org.eclipse.jetty.server.Response
import org.eclipse.jetty.server.Server
import org.eclipse.jetty.server.ServerConnector
import org.eclipse.jetty.server.handler.ContextHandler
import org.eclipse.jetty.server.handler.ResourceHandler
import org.eclipse.jetty.util.resource.ResourceFactory
import org.eclipse.jetty.util.thread.VirtualThreadPool
import org.eclipse.jetty.websocket.server.ServerWebSocketContainer
import org.eclipse.jetty.websocket.server.WebSocketUpgradeHandler

import java.time.Duration
import java.util.concurrent.TimeUnit
import scala.concurrent.duration.FiniteDuration
import scala.jdk.CollectionConverters.*
import scala.util.Try

final class WebSocketServer(hub: SessionHub, capabilities: Set[SessionHub.Capability], settings: WebSocketServer.Settings) {
  private val server: Server = new Server(WebSocketServer.threads())
  private val connector: ServerConnector = new ServerConnector(server)
  private val context: ContextHandler = new ContextHandler()
  private val files: ResourceHandler = new ResourceHandler()
  private val sessions: WebSocketUpgradeHandler = WebSocketUpgradeHandler.from(
    server,
    context,
    (container: ServerWebSocketContainer) => {
      container.setIdleTimeout(Duration.ofNanos(settings.idleTimeout.toNanos))
      container.setMaxOutgoingFrames(settings.maxOutgoingFrames)
      container.addMapping(
        WebSocketServer.Path,
        (request, response, callback) =>
          if (WebSocketServer.sameOrigin(request)) {
            WebSocketEndpoint(hub = hub, capabilities = capabilities)
          } else {
            Response.writeError(request, response, callback, HttpStatus.FORBIDDEN_403)
            null
          }
      )
    }
  )

  connector.setHost(settings.host)
  connector.setPort(settings.port)
  server.addConnector(connector)
  server.setStopTimeout(WebSocketServer.StopTimeout.toMillis)
  files.setBaseResource(
    Option(ResourceFactory.of(server).newClassLoaderResource(settings.resources)).getOrElse(
      throw IllegalArgumentException(s"Static files [${settings.resources}] not found")
    )
  )
  files.setDirAllowed(false)
  files.setWelcomeFiles("index.html")
  files.setCacheControl("no-store")
  sessions.setHandler(files)
  context.setVirtualHosts(settings.allowedHosts.asJava)
  context.setHandler(sessions)
  server.setHandler(context)

  def start(): Unit = server.start()

  def port: Int = connector.getLocalPort

  def stop(): Unit = server.stop()
}

object WebSocketServer {
  val Path: String = "/session"

  val StopTimeout: FiniteDuration = FiniteDuration(5L, TimeUnit.SECONDS)

  final case class Settings(
    host: String,
    allowedHosts: Vector[String],
    port: Int,
    idleTimeout: FiniteDuration,
    resources: String,
    maxOutgoingFrames: Int
  ) {
    require(allowedHosts.nonEmpty, "At least one allowed host must be provided")
    require(port >= 0 && port <= 65535, s"Port must be between 0 and 65535 but [$port] provided")
    require(idleTimeout.toNanos >= 0L, s"Idle timeout must not be negative but [$idleTimeout] provided")
    require(maxOutgoingFrames > 0, s"Outgoing frame limit must be positive but [$maxOutgoingFrames] provided")
  }

  private[ws] def threads(): VirtualThreadPool = {
    val pool = new VirtualThreadPool()
    pool.setName("owe-ws")
    pool
  }

  private[ws] def sameOrigin(request: Request): Boolean =
    Option(request.getHeaders.get(HttpHeader.ORIGIN)).forall { origin =>
      Try(HttpURI.from(origin).getAuthority).toOption.contains(request.getHttpURI.getAuthority)
    }
}
