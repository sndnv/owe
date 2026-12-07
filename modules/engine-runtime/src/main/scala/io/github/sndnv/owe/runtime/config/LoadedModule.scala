package io.github.sndnv.owe.runtime.config

import com.google.protobuf.ByteString
import io.github.sndnv.owe.api.module.GameModule

final case class LoadedModule(module: GameModule, configHash: ByteString)
