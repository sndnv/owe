package io.github.sndnv.owe.api.text

final case class TextRef(key: String, args: Vector[TextArg] = Vector.empty) {
  require(key.nonEmpty, "Text key must not be empty")
}
