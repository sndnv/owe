package io.github.sndnv.owe.simulation.tick

import io.github.sndnv.owe.api.core.FactionId
import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.entity.EntityContext
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.entity.WakeRequest
import io.github.sndnv.owe.api.map.MapSize
import io.github.sndnv.owe.api.map.Orientation
import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.api.map.TileRectangle
import io.github.sndnv.owe.api.placement.Candidate
import io.github.sndnv.owe.api.placement.Placed
import io.github.sndnv.owe.api.system.SimulationSystem
import io.github.sndnv.owe.api.system.SystemStage
import io.github.sndnv.owe.api.system.SystemView
import io.github.sndnv.owe.simulation.map.LayerRegistry
import io.github.sndnv.owe.simulation.map.MapContent
import io.github.sndnv.owe.simulation.map.MapStore
import io.github.sndnv.owe.simulation.tick.RunnerFixture.Note
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.mutable

class PlacementAccessSpec extends AnyFlatSpec with Matchers {
  "A TickRunner" should "let every context read placements" in {
    val fixture = withMap(RunnerFixture())
    import fixture.House
    import fixture.Hut
    import fixture.Shop
    import fixture.create
    import fixture.onReceive
    import fixture.onUpdate
    import fixture.runTicks
    import fixture.runner
    import fixture.systems
    import fixture.trace

    var hut = EntityId.Empty
    def read(occupant: EntityId, placed: Placed, found: List[EntityId], count: Int): String =
      s"$occupant $placed $found $count"
    def fromEntity(context: EntityContext): String = {
      val found = mutable.ListBuffer.empty[EntityId]
      context.foreach(Hut, area)(found += _)
      read(
        occupant = context.occupant(TileCoordinate(x = 4, y = 5)),
        placed = context.placementOf(hut),
        found = found.toList,
        count = context.factionCount(0, FactionId(2))
      )
    }
    def fromView(context: SystemView): String = {
      val found = mutable.ListBuffer.empty[EntityId]
      context.foreach(Hut, area)(found += _)
      read(
        occupant = context.occupant(TileCoordinate(x = 4, y = 5)),
        placed = context.placementOf(hut),
        found = found.toList,
        count = context.factionCount(0, FactionId(2))
      )
    }
    systems = Seq(new SimulationSystem[String](name = "reader", stage = SystemStage.End, cadence = 1L, offset = 0L) {
      override def compute(context: SystemView.Compute): String = fromView(context)

      override def commit(context: SystemView.Commit, result: String): Unit = {
        trace += s"compute $result"
        trace += s"commit ${fromView(context)}"
      }
    })
    hut = runner.place(
      entityType = Hut,
      origin = TileCoordinate(x = 3, y = 4),
      orientation = Orientation.Rotated0,
      variant = 0,
      faction = FactionId(2),
      wake = WakeRequest.Never
    ) {
      _.set(Hut.value, 7)
    }
    val shop = create(Shop, WakeRequest.Never)
    create(House)
    onUpdate = (_, context) => {
      trace += s"read ${fromEntity(context)}"
      context.send(shop, Note("hi"))
      WakeRequest.Never
    }
    onReceive = (_, context, _, _) => trace += s"inbox ${fromEntity(context)}"

    runTicks(0 until 1)

    val expected = read(
      occupant = hut,
      placed = Placed(
        origin = TileCoordinate(x = 3, y = 4),
        orientation = Orientation.Rotated0,
        variant = 0,
        faction = FactionId(2),
        area = TileRectangle(origin = TileCoordinate(x = 3, y = 4), width = 2, height = 2),
        parent = EntityId.Empty,
        slot = 0
      ),
      found = List(hut),
      count = 1
    )
    trace.filterNot(_.startsWith("update")).filterNot(_.startsWith("receive")).toList shouldBe List(
      s"read $expected",
      s"inbox $expected",
      s"compute $expected",
      s"commit $expected"
    )
    runner.inspect(Tick(1L))(fromView) shouldBe expected
    runner.inspect(Tick(1L))(_.get(Hut.value, hut)) shouldBe 7
  }

  it should "free the tiles of placed entities that despawn" in {
    val fixture = withMap(RunnerFixture())
    import fixture.Hut
    import fixture.onUpdate
    import fixture.runTicks
    import fixture.runner

    val hut =
      runner.place(
        entityType = Hut,
        origin = TileCoordinate(x = 3, y = 4),
        orientation = Orientation.Rotated0,
        variant = 0,
        faction = FactionId(1),
        wake = WakeRequest.at(Tick(0L))
      )(_ => ())
    onUpdate = (_, context) => {
      context.despawn()
      WakeRequest.Never
    }

    runner.inspect(Tick(0L))(_.occupant(TileCoordinate(x = 3, y = 4))) shouldBe hut

    runTicks(0 until 1)

    runner.inspect(Tick(1L))(_.occupant(TileCoordinate(x = 3, y = 4))) shouldBe EntityId.Empty
    runner.caches.map(caches => (caches.index, caches.factions)) shouldBe Some((Vector.empty, Vector.empty))
    fixture.mapStore.map(_.state.versions) shouldBe Some(Vector(2L, 0L, 0L, 0L))
  }

  it should "reject spawning placeable types" in {
    val fixture = withMap(RunnerFixture())
    import fixture.House
    import fixture.Hut
    import fixture.create
    import fixture.onUpdate
    import fixture.runTicks
    import fixture.runner

    an[IllegalArgumentException] should be thrownBy runner.initialize(Tick(0L)) { context =>
      context.spawn(Hut, WakeRequest.Never)(_ => ()): Unit
    }

    create(House)
    onUpdate = (_, context) => {
      context.spawn(Hut, WakeRequest.Never)(_ => ())
      WakeRequest.Never
    }

    an[IllegalArgumentException] should be thrownBy runTicks(0 until 1)
  }

  it should "reject writes to engine columns" in {
    val fixture = withMap(RunnerFixture())
    import fixture.Hut
    import fixture.onUpdate
    import fixture.runTicks
    import fixture.runner

    val columns = Hut.engineColumns.getOrElse(fail("Not placeable"))
    val hut =
      runner.place(
        entityType = Hut,
        origin = TileCoordinate(x = 3, y = 4),
        orientation = Orientation.Rotated0,
        variant = 0,
        faction = FactionId(1),
        wake = WakeRequest.at(Tick(0L))
      )(_ => ())

    an[IllegalArgumentException] should be thrownBy runner.initialize(Tick(0L))(
      _.set(column = columns.variant, entity = hut, value = 1)
    )
    an[IllegalArgumentException] should be thrownBy runner.place(
      entityType = Hut,
      origin = TileCoordinate(x = 8, y = 8),
      orientation = Orientation.Rotated0,
      variant = 0,
      faction = FactionId(1),
      wake = WakeRequest.Never
    )(_.set(columns.faction, 3))

    onUpdate = (_, context) => {
      context.set(columns.variant, 1)
      WakeRequest.Never
    }

    an[IllegalArgumentException] should be thrownBy runTicks(0 until 1)
  }

  it should "let entities read the engine columns of others updated in the same phase" in {
    val fixture = withMap(RunnerFixture())
    import fixture.House
    import fixture.Hut
    import fixture.create
    import fixture.onUpdate
    import fixture.runTicks
    import fixture.runner
    import fixture.trace

    val columns = Hut.engineColumns.getOrElse(fail("Not placeable"))
    val hut =
      runner.place(
        entityType = Hut,
        origin = TileCoordinate(x = 3, y = 4),
        orientation = Orientation.Rotated0,
        variant = 0,
        faction = FactionId(1),
        wake = WakeRequest.Never
      )(_ => ())
    create(House)
    onUpdate = (_, context) => {
      trace += s"origin ${context.get(columns.origin, hut)}"
      context.get(Hut.value, hut)
      WakeRequest.Never
    }

    an[IllegalArgumentException] should be thrownBy runTicks(0 until 1)
    trace.toList.last shouldBe s"origin ${TileCoordinate(x = 3, y = 4).value}"
  }

  it should "check candidates against the engine's checks and their type's conditions" in {
    val fixture = withMap(RunnerFixture())
    import fixture.House
    import fixture.Hut
    import fixture.runner
    def candidate(x: Int, y: Int): Candidate =
      Candidate(
        entityType = Hut,
        origin = TileCoordinate(x = x, y = y),
        orientation = Orientation.Rotated0,
        variant = 0,
        faction = FactionId.Empty
      )

    runner.place(
      entityType = Hut,
      origin = TileCoordinate(x = 3, y = 4),
      orientation = Orientation.Rotated0,
      variant = 0,
      faction = FactionId(1),
      wake = WakeRequest.Never
    )(_ => ()): Unit

    runner.check(Tick(0L), candidate(x = 0, y = 0)) shouldBe None
    runner.check(Tick(0L), candidate(x = 4, y = 5)) shouldBe Some("free")
    runner.check(Tick(0L), candidate(x = 19, y = 0)) shouldBe Some("in-bounds")
    an[IllegalArgumentException] should be thrownBy runner.check(
      Tick(0L),
      Candidate(
        entityType = House,
        origin = TileCoordinate(x = 0, y = 0),
        orientation = Orientation.Rotated0,
        variant = 0,
        faction = FactionId.Empty
      )
    )
  }

  it should "reject placements and placement reads in spaces without a map" in {
    val fixture = RunnerFixture()
    import fixture.Hut
    import fixture.runner

    an[IllegalStateException] should be thrownBy runner.check(
      Tick(0L),
      Candidate(
        entityType = Hut,
        origin = TileCoordinate(x = 0, y = 0),
        orientation = Orientation.Rotated0,
        variant = 0,
        faction = FactionId.Empty
      )
    )
    an[IllegalStateException] should be thrownBy runner.place(
      entityType = Hut,
      origin = TileCoordinate(x = 3, y = 4),
      orientation = Orientation.Rotated0,
      variant = 0,
      faction = FactionId(1),
      wake = WakeRequest.Never
    )(_ => ())
    an[IllegalStateException] should be thrownBy runner.inspect(Tick(0L))(_.occupant(TileCoordinate(x = 0, y = 0)))
    runner.caches shouldBe None
  }

  private val area = TileRectangle(origin = TileCoordinate(x = 0, y = 0), width = 10, height = 10)

  private def withMap(fixture: RunnerFixture): RunnerFixture = {
    fixture.mapStore = Some(MapStore(MapContent.flat(MapSize(width = 20, height = 20)), LayerRegistry(Seq.empty)))
    fixture
  }
}
