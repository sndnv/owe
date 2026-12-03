package io.github.sndnv.owe.runtime.observability

import jdk.jfr.Category
import jdk.jfr.Event
import jdk.jfr.Label
import jdk.jfr.Name

@Name("owe.Tick")
@Label("Simulation tick")
@Category(Array("owe"))
final class TickEvent extends Event {
  @Label("Tick")
  var tick: Long = 0L

  @Label("Inputs")
  var inputs: Int = 0
}
