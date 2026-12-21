package io.github.sndnv.owe.game.testbed

import io.github.sndnv.owe.api.text.TextRef
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class TestbedRejectionSpec extends AnyFlatSpec with Matchers {
  "A testbed rejection" should "have a text under the module's rejection keys" in {
    TestbedRejection.values.toSeq.map(_.text) shouldBe
      Seq("malformed", "tax-too-high", "too-many-clusters", "not-a-farm").map(name => TextRef(key = s"testbed.rejection.$name"))
  }
}
