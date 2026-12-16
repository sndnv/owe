package io.github.sndnv.owe.api.movement

import com.typesafe.config.ConfigException
import com.typesafe.config.ConfigFactory
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class RoamingSpec extends AnyFlatSpec with Matchers {
  import RoamingSpec.roaming

  "A Roaming" should "block and add no classes by default" in {
    val created = Roaming(
      layer = "test.road",
      shortDistance = 26,
      longDistance = 52,
      longWalk = Roaming.LongWalk.Every(4),
      directions = Vector(Roaming.Direction.North),
      junctionChoice = Roaming.JunctionChoice.Uniform
    )

    created.blockedBy shouldBe Vector.empty
    created.extraWalkable shouldBe Vector.empty
  }

  it should "reject empty layers, invalid distances and directions and repeated classes" in {
    noException should be thrownBy roaming
    noException should be thrownBy roaming.copy(shortDistance = 1, longDistance = 1)
    noException should be thrownBy roaming.copy(directions = Roaming.Direction.values.toVector)
    noException should be thrownBy roaming.copy(
      blockedBy = Vector("gatehouse", "fence"),
      extraWalkable = Vector("garden", "plaza")
    )
    an[IllegalArgumentException] should be thrownBy roaming.copy(layer = "")
    an[IllegalArgumentException] should be thrownBy roaming.copy(shortDistance = 0)
    an[IllegalArgumentException] should be thrownBy roaming.copy(shortDistance = 53)
    an[IllegalArgumentException] should be thrownBy roaming.copy(directions = Vector.empty)
    an[IllegalArgumentException] should be thrownBy roaming.copy(
      directions = Vector(Roaming.Direction.East, Roaming.Direction.East)
    )
    an[IllegalArgumentException] should be thrownBy roaming.copy(blockedBy = Vector("gatehouse", "gatehouse"))
    an[IllegalArgumentException] should be thrownBy roaming.copy(extraWalkable = Vector("garden", "garden"))
    an[IllegalArgumentException] should be thrownBy roaming.copy(extraWalkable = Vector("gatehouse"))
  }

  "A long walk schedule" should "count at least one walk" in {
    noException should be thrownBy Roaming.LongWalk.Every(1)
    noException should be thrownBy Roaming.LongWalk.OneIn(1)
    an[IllegalArgumentException] should be thrownBy Roaming.LongWalk.Every(0)
    an[IllegalArgumentException] should be thrownBy Roaming.LongWalk.OneIn(0)
  }

  "A Roaming" should "be read from config" in {
    Roaming(
      ConfigFactory.parseString(
        """layer = test.road
          |short-distance = 26
          |long-distance = 52
          |long-walk { one-in = 4 }
          |directions = [north, east, south, west]
          |junction-choice = uniform-without-reverse
          |blocked-by = [gatehouse]
          |extra-walkable = [garden]""".stripMargin
      )
    ) shouldBe Roaming(
      layer = "test.road",
      shortDistance = 26,
      longDistance = 52,
      longWalk = Roaming.LongWalk.OneIn(4),
      directions = Vector(Roaming.Direction.North, Roaming.Direction.East, Roaming.Direction.South, Roaming.Direction.West),
      junctionChoice = Roaming.JunctionChoice.UniformWithoutReverse,
      blockedBy = Vector("gatehouse"),
      extraWalkable = Vector("garden")
    )
    Roaming(
      ConfigFactory.parseString(
        """layer = test.road
          |short-distance = 3
          |long-distance = 5
          |long-walk { every = 2 }
          |directions = [west]
          |junction-choice = uniform""".stripMargin
      )
    ) shouldBe Roaming(
      layer = "test.road",
      shortDistance = 3,
      longDistance = 5,
      longWalk = Roaming.LongWalk.Every(2),
      directions = Vector(Roaming.Direction.West),
      junctionChoice = Roaming.JunctionChoice.Uniform
    )
  }

  it should "require every parameter without a known default" in {
    val complete = Vector(
      "layer = test.road",
      "short-distance = 3",
      "long-distance = 5",
      "long-walk { every = 2 }",
      "directions = [west]",
      "junction-choice = uniform"
    )

    complete.indices.foreach { missing =>
      a[ConfigException.Missing] should be thrownBy Roaming(
        ConfigFactory.parseString(complete.patch(missing, Nil, 1).mkString("\n"))
      )
    }
    an[IllegalArgumentException] should be thrownBy Roaming(
      ConfigFactory.parseString(complete.updated(1, "short-distance = 2.5").mkString("\n"))
    )
    an[IllegalArgumentException] should be thrownBy Roaming(
      ConfigFactory.parseString(complete.updated(4, "directions = [up]").mkString("\n"))
    )
    an[IllegalArgumentException] should be thrownBy Roaming(
      ConfigFactory.parseString(complete.updated(5, "junction-choice = memory").mkString("\n"))
    )
  }

  "A long walk schedule" should "be read from config with exactly one kind" in {
    Roaming.LongWalk(ConfigFactory.parseString("every = 3")) shouldBe Roaming.LongWalk.Every(3)
    Roaming.LongWalk(ConfigFactory.parseString("one-in = 3")) shouldBe Roaming.LongWalk.OneIn(3)
    an[IllegalArgumentException] should be thrownBy Roaming.LongWalk(ConfigFactory.parseString("every = 3, one-in = 3"))
    an[IllegalArgumentException] should be thrownBy Roaming.LongWalk(ConfigFactory.parseString("chance = 3"))
    an[IllegalArgumentException] should be thrownBy Roaming.LongWalk(ConfigFactory.parseString("every = 0"))
    an[IllegalArgumentException] should be thrownBy Roaming.LongWalk(ConfigFactory.parseString("one-in = 0.25"))
  }
}

object RoamingSpec {
  private val roaming: Roaming = Roaming(
    layer = "test.road",
    shortDistance = 26,
    longDistance = 52,
    longWalk = Roaming.LongWalk.Every(4),
    directions = Vector(Roaming.Direction.North, Roaming.Direction.South),
    junctionChoice = Roaming.JunctionChoice.UniformWithoutReverse,
    blockedBy = Vector("gatehouse"),
    extraWalkable = Vector("garden")
  )
}
