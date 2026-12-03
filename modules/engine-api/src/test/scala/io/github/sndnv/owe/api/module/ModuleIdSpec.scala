package io.github.sndnv.owe.api.module

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class ModuleIdSpec extends AnyFlatSpec with Matchers {
  "A ModuleId" should "be created from non-empty values" in {
    ModuleId("test").value shouldBe "test"
  }

  it should "reject empty values" in {
    an[IllegalArgumentException] should be thrownBy ModuleId("")
  }
}
