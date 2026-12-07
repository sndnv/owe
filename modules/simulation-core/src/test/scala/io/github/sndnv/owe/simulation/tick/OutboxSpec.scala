package io.github.sndnv.owe.simulation.tick

import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.simulation.tick.RunnerFixture.Note
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.mutable

class OutboxSpec extends AnyFlatSpec with Matchers {
  "An Outbox envelope" should "be ordered by target, then source, then sequence" in {
    val first = EntityId(index = 1, generation = 0)
    val firstLater = EntityId(index = 1, generation = 1)
    val second = EntityId(index = 2, generation = 0)

    val envelopes = mutable.ArrayBuffer(
      Outbox.Envelope(target = second, source = first, sequence = 0, message = Note("a")),
      Outbox.Envelope(target = firstLater, source = first, sequence = 0, message = Note("b")),
      Outbox.Envelope(target = first, source = second, sequence = 1, message = Note("c")),
      Outbox.Envelope(target = first, source = second, sequence = 0, message = Note("d")),
      Outbox.Envelope(target = first, source = firstLater, sequence = 0, message = Note("e")),
      Outbox.Envelope(target = first, source = first, sequence = 2, message = Note("f")),
      Outbox.Envelope(target = first, source = EntityId.Empty, sequence = 1, message = Note("g")),
      Outbox.Envelope(target = first, source = EntityId.Empty, sequence = 0, message = Note("h"))
    )

    envelopes.sortInPlace().map(_.message).toList shouldBe List("h", "g", "f", "e", "d", "c", "b", "a").map(Note.apply)
  }
}
