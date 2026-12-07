package io.github.sndnv.owe.simulation.tick

import io.github.sndnv.owe.api.core.Fixed
import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.entity.EntityContext
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.entity.WakeRequest
import io.github.sndnv.owe.api.map.MapSize
import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.api.system.SimulationSystem
import io.github.sndnv.owe.api.system.SystemStage
import io.github.sndnv.owe.api.system.SystemView
import io.github.sndnv.owe.simulation.map.MapContent
import io.github.sndnv.owe.simulation.map.MapStore
import io.github.sndnv.owe.simulation.map.TestLayers
import io.github.sndnv.owe.simulation.tick.RunnerFixture.Note
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class MapAccessSpec extends AnyFlatSpec with Matchers {
  "A TickRunner" should "let setup write every kind of layer and every context read it" in {
    val fixture = RunnerFixture()
    import fixture.House
    import fixture.Shop
    import fixture.create
    import fixture.onReceive
    import fixture.onUpdate
    import fixture.runTicks
    import fixture.runner
    import fixture.systems
    import fixture.trace

    fixture.mapStore = Some(MapStore(MapContent.flat(MapSize(width = 4, height = 3)), TestLayers.registry))
    systems = Seq(new SimulationSystem[String](name = "reader", stage = SystemStage.End, cadence = 1L, offset = 0L) {
      override def compute(context: SystemView.Compute): String = read(context)

      override def commit(context: SystemView.Commit, result: String): Unit = {
        trace += s"compute $result"
        trace += s"commit ${read(context)}"
      }
    })
    runner.initialize(Tick(0L)) { context =>
      context.setHeight(tile, -2)
      context.set(layer = TestLayers.count, tile = tile, value = 3)
      context.set(layer = TestLayers.rate, tile = tile, value = Fixed.ratio(1, 2))
      context.set(layer = TestLayers.total, tile = tile, value = 4L)
      context.set(layer = TestLayers.since, tile = tile, value = Tick(5L))
      context.set(layer = TestLayers.owner, tile = tile, value = owner)
      context.set(layer = TestLayers.open, tile = tile, value = true)
    }
    val shop = create(Shop, WakeRequest.Never)
    create(House)
    onUpdate = (_, context) => {
      trace += s"read ${read(context)}"
      context.send(shop, Note("hi"))
      WakeRequest.Never
    }
    onReceive = (_, context, _, _) => trace += s"inbox ${read(context)}"

    runTicks(0 until 1)

    val expected = s"Some(MapSize(4,3)) -2 3 32768 4 5 ${owner.value} true"
    trace.filterNot(_.startsWith("update")).filterNot(_.startsWith("receive")).toList shouldBe List(
      s"read $expected",
      s"inbox $expected",
      s"compute $expected",
      s"commit $expected"
    )
    runner.inspect(Tick(1L))(view => read(view)) shouldBe expected
  }

  it should "let later stages read what systems wrote earlier in the tick" in {
    val fixture = RunnerFixture()
    import fixture.House
    import fixture.TestSystem
    import fixture.create
    import fixture.onUpdate
    import fixture.runTicks
    import fixture.systems
    import fixture.trace

    fixture.mapStore = Some(MapStore(MapContent.flat(MapSize(width = 4, height = 3)), TestLayers.registry))
    systems = Seq(TestSystem("terrain", SystemStage.AfterTerrain) { context =>
      context.set(layer = TestLayers.count, tile = tile, value = context.tick.value.toInt + 10)
    })
    create(House)
    onUpdate = (_, context) => {
      trace += s"count ${context.get(TestLayers.count, tile)}"
      WakeRequest.at(Tick(context.tick.value + 1L))
    }

    runTicks(0 until 3)

    trace.filter(_.startsWith("count")).toList shouldBe List("count 10", "count 11", "count 12")
    fixture.mapStore.map(_.state.versions) shouldBe Some(Vector(3L))
  }

  it should "reject map access in spaces without a map" in {
    val fixture = RunnerFixture()
    import fixture.House
    import fixture.create
    import fixture.onUpdate
    import fixture.runTicks
    import fixture.runner
    import fixture.trace

    runner.inspect(Tick(0L))(_.mapSize) shouldBe None
    an[IllegalStateException] should be thrownBy runner.inspect(Tick(0L))(_.get(TestLayers.count, tile))
    an[IllegalStateException] should be thrownBy runner.initialize(Tick(0L))(_.setHeight(tile, 1))

    create(House)
    onUpdate = (_, context) => {
      trace += s"map ${context.mapSize}"
      context.height(tile)
      WakeRequest.Never
    }

    an[IllegalStateException] should be thrownBy runTicks(0 until 1)
    trace.toList shouldBe List("update 0 house 0", "map None")
  }

  it should "reject map access outside of the callbacks the contexts were provided to" in {
    val fixture = RunnerFixture()
    import fixture.House
    import fixture.create
    import fixture.onUpdate
    import fixture.runTicks
    import fixture.runner

    fixture.mapStore = Some(MapStore(MapContent.flat(MapSize(width = 4, height = 3)), TestLayers.registry))
    var entityContext: Option[EntityContext] = None
    var setupContext: Option[SystemView.Setup] = None
    runner.initialize(Tick(0L))(context => setupContext = Some(context))
    create(House)
    onUpdate = (_, context) => {
      entityContext = Some(context)
      WakeRequest.Never
    }

    runTicks(0 until 1)

    entityContext.map { context =>
      an[IllegalStateException] should be thrownBy context.mapSize
      an[IllegalStateException] should be thrownBy context.height(tile)
      an[IllegalStateException] should be thrownBy context.get(TestLayers.open, tile)
    } should not be empty
    setupContext.map { context =>
      an[IllegalStateException] should be thrownBy context.mapSize
      an[IllegalStateException] should be thrownBy context.setHeight(tile, 1)
      an[IllegalStateException] should be thrownBy context.set(layer = TestLayers.open, tile = tile, value = true)
    } should not be empty
  }

  private val tile = TileCoordinate(x = 2, y = 1)

  private val owner = EntityId(index = 9, generation = 2)

  private def read(context: EntityContext): String =
    describe(
      mapSize = context.mapSize,
      height = context.height(tile),
      count = context.get(TestLayers.count, tile),
      rate = context.get(TestLayers.rate, tile),
      total = context.get(TestLayers.total, tile),
      since = context.get(TestLayers.since, tile),
      owner = context.get(TestLayers.owner, tile),
      open = context.get(TestLayers.open, tile)
    )

  private def read(context: SystemView): String =
    describe(
      mapSize = context.mapSize,
      height = context.height(tile),
      count = context.get(TestLayers.count, tile),
      rate = context.get(TestLayers.rate, tile),
      total = context.get(TestLayers.total, tile),
      since = context.get(TestLayers.since, tile),
      owner = context.get(TestLayers.owner, tile),
      open = context.get(TestLayers.open, tile)
    )

  private def describe(
    mapSize: Option[MapSize],
    height: Int,
    count: Int,
    rate: Fixed,
    total: Long,
    since: Tick,
    owner: EntityId,
    open: Boolean
  ): String =
    s"$mapSize $height $count ${rate.raw} $total ${since.value} ${owner.value} $open"
}
