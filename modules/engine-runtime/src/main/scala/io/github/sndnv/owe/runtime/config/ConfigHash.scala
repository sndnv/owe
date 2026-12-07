package io.github.sndnv.owe.runtime.config

import com.google.protobuf.ByteString
import com.typesafe.config.Config
import com.typesafe.config.ConfigRenderOptions

import java.nio.charset.StandardCharsets
import java.security.MessageDigest

object ConfigHash {
  val Empty: ByteString = digest(Array.emptyByteArray)

  def of(config: Config): ByteString =
    if (config.isEmpty) Empty
    else digest(config.root.render(ConfigRenderOptions.concise()).getBytes(StandardCharsets.UTF_8))

  private def digest(bytes: Array[Byte]): ByteString =
    ByteString.copyFrom(MessageDigest.getInstance("SHA-256").digest(bytes))
}
