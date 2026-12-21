package io.github.sndnv.owe.runtime.session

import io.github.sndnv.owe.protocol.session.ServerMessage

trait Link {
  def send(message: ServerMessage): Unit

  def close(): Unit
}
