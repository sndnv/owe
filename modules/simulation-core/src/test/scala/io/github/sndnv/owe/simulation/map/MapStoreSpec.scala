package io.github.sndnv.owe.simulation.map

import io.github.sndnv.owe.api.core.Fixed
import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.map.MapSize
import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.api.map.TileLayer
import io.github.sndnv.owe.api.map.TileLayers
import io.github.sndnv.owe.api.map.TileRectangle
import io.github.sndnv.owe.api.module.migration.ColumnState
import io.github.sndnv.owe.simulation.SimulationState
import org.scalactic.source.Position
import org.scalatest.Assertion
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class MapStoreSpec extends AnyFlatSpec with Matchers {
  import MapStoreSpec.Others

  "A MapStore" should "start with default values" in {
    val store = MapStore(MapContent.flat(mapSize), TestLayers.registry)

    Seq(TileCoordinate(x = 0, y = 0), corner).foreach { tile =>
      store.height(tile) shouldBe 0
      store.get(TestLayers.count, tile) shouldBe 0
      store.get(TestLayers.rate, tile) shouldBe Fixed.fromInt(0)
      store.get(TestLayers.total, tile) shouldBe 0L
      store.get(TestLayers.since, tile) shouldBe Tick(0L)
      store.get(TestLayers.owner, tile) shouldBe EntityId.Empty
      store.get(TestLayers.open, tile) shouldBe false
    }
    store.size shouldBe mapSize
    store.state.versions shouldBe Vector.fill(6)(0L)
  }

  it should "load map content in row-major order without counting it as changes" in {
    val content = MapContent
      .generate(mapSize)(tile => tile.y * 100 + tile.x)
      .copy(layers =
        Vector(
          ColumnState.IntValues("test.count", tiles.map(_.x)),
          ColumnState.FixedValues("test.rate", tiles.map(tile => Fixed.fromInt(tile.y))),
          ColumnState.LongValues("test.total", tiles.map(_.x.toLong * 3L)),
          ColumnState.TickValues("test.since", tiles.map(tile => Tick(tile.y.toLong))),
          ColumnState.EntityIdValues("test.owner", tiles.map(tile => EntityId(index = tile.x, generation = tile.y))),
          ColumnState.BooleanValues("test.open", tiles.map(_.x % 2 == 0))
        )
      )

    val store = MapStore(content, TestLayers.registry)

    tiles.foreach { tile =>
      store.height(tile) shouldBe tile.y * 100 + tile.x
      store.get(TestLayers.count, tile) shouldBe tile.x
      store.get(TestLayers.rate, tile) shouldBe Fixed.fromInt(tile.y)
      store.get(TestLayers.total, tile) shouldBe tile.x.toLong * 3L
      store.get(TestLayers.since, tile) shouldBe Tick(tile.y.toLong)
      store.get(TestLayers.owner, tile) shouldBe EntityId(index = tile.x, generation = tile.y)
      store.get(TestLayers.open, tile) shouldBe (tile.x % 2 == 0)
    }
    store.state shouldBe SimulationState.SpaceMap(
      size = mapSize,
      heights = content.heights,
      layers = content.layers,
      versions = Vector.fill(6)(0L)
    )
  }

  it should "start the layers that map content leaves out at their defaults" in {
    val content =
      MapContent.flat(mapSize).copy(layers = Vector(ColumnState.BooleanValues("test.open", Vector.fill(tiles.size)(true))))

    val store = MapStore(content, TestLayers.registry)

    store.get(TestLayers.open, corner) shouldBe true
    store.get(TestLayers.count, corner) shouldBe 0
    store.get(TestLayers.owner, corner) shouldBe EntityId.Empty
  }

  it should "reject map content that does not match its layers" in {
    val counts = ColumnState.IntValues("test.count", Vector.fill(tiles.size)(1))
    def rejectsContent(content: MapContent)(using Position): Assertion =
      an[IllegalArgumentException] should be thrownBy MapStore(content, TestLayers.registry)

    rejectsContent(MapContent.flat(mapSize).copy(heights = Vector(1)))
    rejectsContent(MapContent.flat(mapSize).copy(layers = Vector(counts, counts)))
    rejectsContent(
      MapContent.flat(mapSize).copy(layers = Vector(counts, ColumnState.IntValues("test.unknown", Vector.fill(tiles.size)(1))))
    )
    rejectsContent(
      MapContent.flat(mapSize).copy(layers = Vector(ColumnState.LongValues("test.count", Vector.fill(tiles.size)(1L))))
    )
    rejectsContent(MapContent.flat(mapSize).copy(layers = Vector(ColumnState.IntValues("test.count", Vector(1)))))
  }

  it should "store values of every kind" in {
    val store = filled()

    store.height(TileCoordinate(x = 1, y = 0)) shouldBe -5
    store.get(TestLayers.count, TileCoordinate(x = 16, y = 0)) shouldBe 7
    store.get(TestLayers.rate, TileCoordinate(x = 0, y = 1)) shouldBe Fixed.ratio(1, 4)
    store.get(TestLayers.total, corner) shouldBe (1L << 40)
    store.get(TestLayers.since, TileCoordinate(x = 2, y = 0)) shouldBe Tick(3L)
    store.get(TestLayers.owner, TileCoordinate(x = 0, y = 16)) shouldBe owner
    store.get(TestLayers.open, TileCoordinate(x = 39, y = 0)) shouldBe true
    store.get(TestLayers.open, TileCoordinate(x = 38, y = 0)) shouldBe false
  }

  it should "keep every tile apart" in {
    val store = MapStore(MapContent.flat(mapSize), TestLayers.registry)

    tiles.foreach(tile => store.setHeight(tile, tile.y * 100 + tile.x))

    tiles.map(store.height) shouldBe tiles.map(tile => tile.y * 100 + tile.x)
  }

  it should "count the changes to each chunk" in {
    val store = MapStore(MapContent.flat(mapSize), TestLayers.registry)
    val expected = (0 until mapSize.chunkCount).map(chunk => tiles.count(mapSize.chunkIndex(_) == chunk).toLong).toVector

    tiles.foreach(tile => store.setHeight(tile, 1))

    expected shouldBe Vector(256L, 256L, 128L, 64L, 64L, 32L)
    store.state.versions shouldBe expected

    tiles.foreach(tile => store.setHeight(tile, 1))

    store.state.versions shouldBe expected
  }

  it should "count changes to every kind of layer" in {
    val store = MapStore(MapContent.flat(mapSize), TestLayers.registry)
    val tile = TileCoordinate(x = 17, y = 3)

    (0 until 2).foreach { _ =>
      store.setHeight(tile, 2)
      store.set(layer = TestLayers.count, tile = tile, value = 1)
      store.set(layer = TestLayers.rate, tile = tile, value = Fixed.ratio(1, 2))
      store.set(layer = TestLayers.total, tile = tile, value = 5L)
      store.set(layer = TestLayers.since, tile = tile, value = Tick(2L))
      store.set(layer = TestLayers.owner, tile = tile, value = owner)
      store.set(layer = TestLayers.open, tile = tile, value = true)
    }

    store.state.versions shouldBe Vector(0L, 7L, 0L, 0L, 0L, 0L)
  }

  it should "reject tiles outside of the map" in {
    val store = MapStore(MapContent.flat(mapSize), TestLayers.registry)

    Seq(TileCoordinate(x = 40, y = 0), TileCoordinate(x = 0, y = 20)).foreach { tile =>
      an[IllegalArgumentException] should be thrownBy store.height(tile)
      an[IllegalArgumentException] should be thrownBy store.setHeight(tile, 1)
      an[IllegalArgumentException] should be thrownBy store.get(TestLayers.count, tile)
      an[IllegalArgumentException] should be thrownBy store.set(layer = TestLayers.total, tile = tile, value = 1L)
      an[IllegalArgumentException] should be thrownBy store.set(layer = TestLayers.open, tile = tile, value = true)
    }
  }

  it should "reject layers that are not registered" in {
    val tile = TileCoordinate(x = 0, y = 0)

    Seq(MapStore(MapContent.flat(mapSize), TestLayers.registry), MapStore(MapContent.flat(mapSize), LayerRegistry(Seq.empty)))
      .foreach { store =>
        an[IllegalArgumentException] should be thrownBy store.get(Others.count, tile)
        an[IllegalArgumentException] should be thrownBy store.set(layer = Others.count, tile = tile, value = 1)
        an[IllegalArgumentException] should be thrownBy store.get(Others.total, tile)
        an[IllegalArgumentException] should be thrownBy store.set(layer = Others.total, tile = tile, value = 1L)
        an[IllegalArgumentException] should be thrownBy store.get(Others.open, tile)
        an[IllegalArgumentException] should be thrownBy store.set(layer = Others.open, tile = tile, value = true)
      }
  }

  it should "give the box of tiles around a tile, clipped to the map" in {
    def box(x: Int, y: Int, width: Int, height: Int): TileRectangle =
      TileRectangle(origin = TileCoordinate(x = x, y = y), width = width, height = height)

    MapStore.around(size = mapSize, tile = TileCoordinate(x = 10, y = 5), margin = 0) shouldBe box(
      x = 10,
      y = 5,
      width = 1,
      height = 1
    )
    MapStore.around(size = mapSize, tile = TileCoordinate(x = 10, y = 5), margin = 2) shouldBe box(
      x = 8,
      y = 3,
      width = 5,
      height = 5
    )
    MapStore.around(size = mapSize, tile = TileCoordinate(x = 1, y = 0), margin = 2) shouldBe box(
      x = 0,
      y = 0,
      width = 4,
      height = 3
    )
    MapStore.around(size = mapSize, tile = corner, margin = 3) shouldBe box(x = 36, y = 16, width = 4, height = 4)
    MapStore.around(size = mapSize, tile = corner, margin = Int.MaxValue) shouldBe box(x = 0, y = 0, width = 40, height = 20)
  }

  it should "capture its values in row-major order" in {
    def values[A](default: A, updates: (Int, A)*): Vector[A] =
      updates.foldLeft(Vector.fill(tiles.size)(default)) { case (current, (index, value)) => current.updated(index, value) }

    filled().state shouldBe SimulationState.SpaceMap(
      size = mapSize,
      heights = values(0, 1 -> -5),
      layers = Vector(
        ColumnState.IntValues("test.count", values(0, 16 -> 7)),
        ColumnState.FixedValues("test.rate", values(Fixed.fromInt(0), 40 -> Fixed.ratio(1, 4))),
        ColumnState.LongValues("test.total", values(0L, 799 -> (1L << 40))),
        ColumnState.TickValues("test.since", values(Tick(0L), 2 -> Tick(3L))),
        ColumnState.EntityIdValues("test.owner", values(EntityId.Empty, 640 -> owner)),
        ColumnState.BooleanValues("test.open", values(false, 39 -> true))
      ),
      versions = Vector(3L, 1L, 1L, 1L, 0L, 1L)
    )
  }

  it should "be restored from its state" in {
    val original = filled()

    val restored = MapStore.restore(original.state, TestLayers.registry)

    restored.state shouldBe original.state
    restored.get(TestLayers.owner, TileCoordinate(x = 0, y = 16)) shouldBe owner

    restored.set(layer = TestLayers.count, tile = TileCoordinate(x = 0, y = 0), value = 1)

    restored.state.versions shouldBe Vector(4L, 1L, 1L, 1L, 0L, 1L)
  }

  it should "restore layers saved in any order" in {
    val state = filled().state

    MapStore.restore(state.copy(layers = state.layers.reverse), TestLayers.registry).state shouldBe state
  }

  it should "reject invalid states" in {
    val state = filled().state
    val tileCount = tiles.size

    rejects(state.copy(heights = state.heights.drop(1)))
    rejects(state.copy(layers = state.layers.drop(1)))
    rejects(state.copy(layers = state.layers :+ ColumnState.IntValues("test.extra", Vector.fill(tileCount)(0))))
    rejects(state.copy(layers = state.layers.updated(0, ColumnState.LongValues("test.count", Vector.fill(tileCount)(0L)))))
    rejects(state.copy(layers = state.layers.updated(5, ColumnState.BooleanValues("test.open", Vector(true)))))
    rejects(state.copy(versions = state.versions.drop(1)))
    rejects(state.copy(versions = state.versions.updated(4, -1L)))
    an[IllegalArgumentException] should be thrownBy MapStore.restore(state, LayerRegistry(Seq.empty))
  }

  private val mapSize = MapSize(width = 40, height = 20)

  private val tiles = MapContent.rowMajor(mapSize)

  private val corner = TileCoordinate(x = 39, y = 19)

  private val owner = EntityId(index = 3, generation = 1)

  private def filled(): MapStore = {
    val store = MapStore(MapContent.flat(mapSize), TestLayers.registry)
    store.setHeight(TileCoordinate(x = 1, y = 0), -5)
    store.set(layer = TestLayers.count, tile = TileCoordinate(x = 16, y = 0), value = 7)
    store.set(layer = TestLayers.rate, tile = TileCoordinate(x = 0, y = 1), value = Fixed.ratio(1, 4))
    store.set(layer = TestLayers.total, tile = corner, value = 1L << 40)
    store.set(layer = TestLayers.since, tile = TileCoordinate(x = 2, y = 0), value = Tick(3L))
    store.set(layer = TestLayers.owner, tile = TileCoordinate(x = 0, y = 16), value = owner)
    store.set(layer = TestLayers.open, tile = TileCoordinate(x = 39, y = 0), value = true)
    store
  }

  private def rejects(state: SimulationState.SpaceMap)(using Position): Assertion =
    an[IllegalArgumentException] should be thrownBy MapStore.restore(state, TestLayers.registry)
}

object MapStoreSpec {
  object Others extends TileLayers {
    val count: TileLayer.OfInt = intLayer("others.count")
    val total: TileLayer.OfLong = longLayer("others.total")
    val open: TileLayer.OfBoolean = booleanLayer("others.open")
  }
}
