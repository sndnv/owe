package io.github.sndnv.owe.transport.loopback

import io.github.sndnv.owe.protocol.session.ClientMessage
import io.github.sndnv.owe.protocol.session.ServerMessage
import io.github.sndnv.owe.runtime.session.Link
import io.github.sndnv.owe.runtime.session.SessionHub

import java.util.concurrent.ConcurrentLinkedQueue

final class LoopbackClient(hub: SessionHub, capabilities: Set[SessionHub.Capability]) {
  private val received: ConcurrentLinkedQueue[ServerMessage] = ConcurrentLinkedQueue()
  @volatile private var open: Boolean = true

  private val connection: SessionHub.Connection = hub.connect(
    link = new Link {
      override def send(message: ServerMessage): Unit = received.add(message): Unit

      override def close(): Unit = open = false
    },
    capabilities = capabilities
  )

  def send(message: ClientMessage): Unit = connection.receive(message)

  def poll(): Option[ServerMessage] = Option(received.poll())

  def drain(): Vector[ServerMessage] = Iterator.continually(received.poll()).takeWhile(_ != null).toVector

  def closed: Boolean = !open

  def disconnect(): Unit = {
    open = false
    connection.disconnect()
  }
}
