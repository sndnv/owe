package io.github.sndnv.owe.api.movement

import io.github.sndnv.owe.api.core.Tick

final case class Segment(from: Location, to: Location, start: Tick, end: Tick)
