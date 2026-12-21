package io.github.sndnv.owe.app

import com.typesafe.config.ConfigException
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class MainSpec extends AnyFlatSpec with Matchers {
  "Main" should "read the defaults with arguments layered over them, later ones winning" in {
    val config = Main.config(Vector("owe.app.server.port = 9000", "owe.app.server { port = 9001, host = localhost }"))

    config.getInt("owe.app.server.port") shouldBe 9001
    config.getString("owe.app.server.host") shouldBe "localhost"
    config.getString("owe.app.module.id") shouldBe "testbed-transit"
    Main.config(Vector.empty).getInt("owe.app.server.port") shouldBe 8080
  }

  it should "reject arguments that are not valid settings" in {
    a[ConfigException] should be thrownBy Main.config(Vector("owe.app.server {"))
  }

  it should "not start with invalid settings" in {
    a[ConfigException] should be thrownBy Main.main(Array("owe.app.server.port = unknown"))
  }
}
