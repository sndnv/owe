package io.github.sndnv.owe.api.placement

import com.typesafe.config.ConfigException
import com.typesafe.config.ConfigFactory
import io.github.sndnv.owe.api.map.TileOffset
import io.github.sndnv.owe.api.placement.Condition.AllOf
import io.github.sndnv.owe.api.placement.Condition.AnyOf
import io.github.sndnv.owe.api.placement.Condition.Attached
import io.github.sndnv.owe.api.placement.Condition.Comparison
import io.github.sndnv.owe.api.placement.Condition.Custom
import io.github.sndnv.owe.api.placement.Condition.Flat
import io.github.sndnv.owe.api.placement.Condition.Free
import io.github.sndnv.owe.api.placement.Condition.Height
import io.github.sndnv.owe.api.placement.Condition.InBounds
import io.github.sndnv.owe.api.placement.Condition.Layer
import io.github.sndnv.owe.api.placement.Condition.Near
import io.github.sndnv.owe.api.placement.Condition.Not
import io.github.sndnv.owe.api.placement.Condition.Quantifier
import io.github.sndnv.owe.api.placement.Condition.Tiles
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class ConditionSpec extends AnyFlatSpec with Matchers {
  "A Condition" should "be read from config with defaults" in {
    read("type = in-bounds") shouldBe InBounds()
    read("type = free") shouldBe Free()
    read("type = flat") shouldBe Flat()
    read("type = height, min = -1, max = 2") shouldBe Height(min = -1, max = 2)
    read("type = layer, layer = test.water, comparison = \"=\", value = true") shouldBe
      Layer(layer = "test.water", comparison = Comparison.Equal, value = "true")
    read("type = near, types = [test.road, test.path], distance = 2") shouldBe
      Near(types = Vector("test.road", "test.path"), distance = 2)
    read("type = custom, name = test.blessed") shouldBe Custom(name = "test.blessed", label = "test.blessed")
    read("type = not, condition = { type = free }") shouldBe Not(Free())
    read("type = attached") shouldBe Attached()
  }

  it should "be read from config with every setting" in {
    read("type = in-bounds, tiles = access, label = reachable") shouldBe InBounds(Tiles.Access, label = "reachable")
    read("type = free, tiles = footprint, label = empty") shouldBe Free(Tiles.Footprint, label = "empty")
    read("type = flat, tolerance = 2, tiles = access, label = level") shouldBe
      Flat(tolerance = 2, tiles = Tiles.Access, label = "level")
    read("type = height, min = 0, max = 3, tiles = access, label = low") shouldBe
      Height(min = 0, max = 3, tiles = Tiles.Access, label = "low")
    read(
      """type = layer
        |layer = test.fertility
        |comparison = ">="
        |value = 0.5
        |quantifier = any
        |tiles = { offsets = [{ dx = 0, dy = -1 }, { dx = 2, dy = 3 }] }
        |label = fertile
        |""".stripMargin
    ) shouldBe Layer(
      layer = "test.fertility",
      comparison = Comparison.GreaterOrEqual,
      value = "0.5",
      quantifier = Quantifier.AnyTile,
      tiles = Tiles.Offsets(Vector(TileOffset(0, -1), TileOffset(2, 3))),
      label = "fertile"
    )
    read("type = layer, layer = test.depth, comparison = \"<\", value = 3, quantifier = every") shouldBe
      Layer(layer = "test.depth", comparison = Comparison.Less, value = "3", quantifier = Quantifier.EveryTile)
    read("type = near, types = [test.road], distance = 1, tiles = access, label = road-access") shouldBe
      Near(types = Vector("test.road"), distance = 1, tiles = Tiles.Access, label = "road-access")
    read("type = custom, name = test.blessed, label = holy") shouldBe Custom(name = "test.blessed", label = "holy")
    read("type = not, condition = { type = free }, label = taken") shouldBe Not(Free(), label = "taken")
    read("type = attached, label = on-road") shouldBe Attached(label = "on-road")
  }

  it should "read every comparison" in {
    Seq(
      "=" -> Comparison.Equal,
      "!=" -> Comparison.NotEqual,
      "<" -> Comparison.Less,
      "<=" -> Comparison.LessOrEqual,
      ">" -> Comparison.Greater,
      ">=" -> Comparison.GreaterOrEqual
    ).foreach { (text, comparison) =>
      read(s"""type = layer, layer = test.depth, comparison = "$text", value = 1""") shouldBe
        Layer(layer = "test.depth", comparison = comparison, value = "1")
    }
  }

  it should "read nested and listed conditions" in {
    read(
      """type = all
        |label = everything
        |conditions = [
        |  { type = free }
        |  { type = any, conditions = [{ type = flat }, { type = not, condition = { type = in-bounds } }] }
        |]
        |""".stripMargin
    ) shouldBe AllOf(Vector(Free(), AnyOf(Vector(Flat(), Not(InBounds())))), label = "everything")
    read("type = any, conditions = [{ type = free }], label = either") shouldBe AnyOf(Vector(Free()), label = "either")
    read("type = all, conditions = []") shouldBe AllOf(Vector.empty)
    Condition.all(
      config = ConfigFactory.parseString("conditions = [{ type = free }, { type = flat }]"),
      path = "conditions"
    ) shouldBe AllOf(Vector(Free(), Flat()))
  }

  it should "reject unknown types, tiles, comparisons and quantifiers" in {
    an[IllegalArgumentException] should be thrownBy read("type = everywhere")
    an[IllegalArgumentException] should be thrownBy read("type = free, tiles = around")
    an[IllegalArgumentException] should be thrownBy read("type = layer, layer = test.depth, comparison = \"~\", value = 1")
    an[IllegalArgumentException] should be thrownBy read(
      "type = layer, layer = test.depth, comparison = \"=\", value = 1, quantifier = most"
    )
  }

  it should "reject incomplete config" in {
    a[ConfigException.Missing] should be thrownBy read("label = nothing")
    a[ConfigException.Missing] should be thrownBy read("type = height, min = 0")
    a[ConfigException.Missing] should be thrownBy read("type = near, types = [test.road]")
    a[ConfigException.Missing] should be thrownBy read("type = free, tiles = { }")
    a[ConfigException.Missing] should be thrownBy read("type = free, tiles = { offsets = [{ dx = 1 }] }")
  }

  it should "reject numbers that are not integers" in {
    an[IllegalArgumentException] should be thrownBy read("type = flat, tolerance = 0.5")
    an[IllegalArgumentException] should be thrownBy read("type = height, min = 0.5, max = 2")
    an[IllegalArgumentException] should be thrownBy read("type = height, min = 0, max = 2.5")
    an[IllegalArgumentException] should be thrownBy read("type = near, types = [test.road], distance = 2.9")
    an[IllegalArgumentException] should be thrownBy read("type = free, tiles = { offsets = [{ dx = 1.5, dy = 0 }] }")
    an[IllegalArgumentException] should be thrownBy read("type = free, tiles = { offsets = [{ dx = 1, dy = 1e3 }] }")
  }

  private def read(text: String): Condition =
    Condition(ConfigFactory.parseString(text))
}
