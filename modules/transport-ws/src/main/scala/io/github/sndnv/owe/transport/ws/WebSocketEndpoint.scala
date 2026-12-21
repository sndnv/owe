package io.github.sndnv.owe.transport.ws

import io.github.sndnv.owe.protocol.session.ClientMessage
import io.github.sndnv.owe.protocol.session.ServerMessage
import io.github.sndnv.owe.protocol.session.SessionCodec
import io.github.sndnv.owe.runtime.session.Link
import io.github.sndnv.owe.runtime.session.SessionHub
import org.eclipse.jetty.websocket.api.Callback
import org.eclipse.jetty.websocket.api.Session
import org.eclipse.jetty.websocket.api.annotations.OnWebSocketClose
import org.eclipse.jetty.websocket.api.annotations.OnWebSocketMessage
import org.eclipse.jetty.websocket.api.annotations.OnWebSocketOpen
import org.eclipse.jetty.websocket.api.annotations.WebSocket

import java.io.InputStream
import java.util.concurrent.ExecutorService
import java.util.concurrent.Executors
import java.util.concurrent.atomic.AtomicReference

@WebSocket
final class WebSocketEndpoint(hub: SessionHub, capabilities: Set[SessionHub.Capability]) {
  private val outgoing: ExecutorService = Executors.newSingleThreadExecutor(Thread.ofVirtual().name("owe-ws-session").factory())
  private val connection: AtomicReference[Option[SessionHub.Connection]] = AtomicReference(None)

  @OnWebSocketOpen
  def opened(session: Session): Unit =
    connection.set(
      Some(
        hub.connect(
          link = new Link {
            override def send(message: ServerMessage): Unit =
              outgoing.execute(() =>
                session.sendText(
                  SessionCodec.toJson(message),
                  new Callback {
                    override def succeed(): Unit = ()

                    override def fail(error: Throwable): Unit = session.disconnect()
                  }
                )
              )

            override def close(): Unit = outgoing.execute(() => session.close())
          },
          capabilities = capabilities
        )
      )
    )

  @OnWebSocketMessage
  def text(message: String): Unit =
    receive(SessionCodec.clientFromJson(message).getOrElse(ClientMessage()))

  @OnWebSocketMessage
  def binary(stream: InputStream): Unit = {
    stream.close()
    receive(ClientMessage())
  }

  @OnWebSocketClose
  def closed(): Unit = {
    connection.getAndSet(None).foreach(_.disconnect())
    outgoing.shutdown()
  }

  private def receive(message: ClientMessage): Unit = connection.get.foreach(_.receive(message))
}
