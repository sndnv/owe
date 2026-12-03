package io.github.sndnv.owe.api.random

final case class RandomPurpose(name: String) {
  val key: Long = name.hashCode.toLong
}
