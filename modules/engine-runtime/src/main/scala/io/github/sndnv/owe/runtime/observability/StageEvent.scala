package io.github.sndnv.owe.runtime.observability

import jdk.jfr.Category
import jdk.jfr.Event
import jdk.jfr.Label
import jdk.jfr.Name

@Name("owe.Stage")
@Label("Simulation stage")
@Category(Array("owe"))
final class StageEvent extends Event {
  @Label("Tick")
  var tick: Long = 0L

  @Label("Space")
  var space: Int = 0

  @Label("Stage")
  var stage: String = ""

  @Label("Count")
  var count: Int = 0
}
