package io.github.sndnv.owe.game.testbed.town

import io.github.sndnv.owe.api.text.TextRef
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class TownRejectionSpec extends AnyFlatSpec with Matchers {
  "A town rejection" should "have a text under the module's rejection keys" in {
    TownRejection.values.toSeq.map(_.text) shouldBe
      Seq("malformed", "not-a-home").map(name => TextRef(key = s"testbed-town.rejection.$name"))
  }
}
