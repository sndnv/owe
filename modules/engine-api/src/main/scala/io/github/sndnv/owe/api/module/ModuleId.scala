package io.github.sndnv.owe.api.module

opaque type ModuleId = String

object ModuleId {
  def apply(value: String): ModuleId = {
    require(value.nonEmpty, "Module ID must not be empty")
    value
  }

  extension (id: ModuleId) def value: String = id
}
