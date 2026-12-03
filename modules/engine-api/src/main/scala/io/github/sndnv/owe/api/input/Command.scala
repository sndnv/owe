package io.github.sndnv.owe.api.input

import io.github.sndnv.owe.api.entity.Message

final case class Command(action: InputAction) extends Message
