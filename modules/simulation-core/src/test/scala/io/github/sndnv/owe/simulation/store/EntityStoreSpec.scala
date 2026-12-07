package io.github.sndnv.owe.simulation.store

import io.github.sndnv.owe.api.core.Fixed
import io.github.sndnv.owe.api.core.SpaceId
import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.simulation.store.TestEntityTypes.House
import io.github.sndnv.owe.simulation.store.TestEntityTypes.Shop
import io.github.sndnv.owe.simulation.store.TestEntityTypes.Walker
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class EntityStoreSpec extends AnyFlatSpec with Matchers {
  "An EntityStore" should "spawn entities with default column values" in {
    val store = createStore()
    val house = store.spawn(House, space)

    store.get(House.population, house) shouldBe 0
    store.get(House.rate, house) shouldBe Fixed.fromRaw(0)
    store.get(House.total, house) shouldBe 0L
    store.get(House.since, house) shouldBe Tick(0L)
    store.get(House.resident, house) shouldBe EntityId.Empty
    store.get(House.occupied, house) shouldBe false
  }

  it should "update column values" in {
    val store = createStore()
    val house = store.spawn(House, space)
    val walker = store.spawn(Walker, space)

    store.set(column = House.population, id = house, value = 12)
    store.set(column = House.rate, id = house, value = Fixed.ratio(1, 2))
    store.set(column = House.total, id = house, value = Long.MaxValue)
    store.set(column = House.since, id = house, value = Tick(42L))
    store.set(column = House.resident, id = house, value = walker)
    store.set(column = House.occupied, id = house, value = true)

    store.get(House.population, house) shouldBe 12
    store.get(House.rate, house) shouldBe Fixed.ratio(1, 2)
    store.get(House.total, house) shouldBe Long.MaxValue
    store.get(House.since, house) shouldBe Tick(42L)
    store.get(House.resident, house) shouldBe walker
    store.get(House.occupied, house) shouldBe true
  }

  it should "keep entity IDs and values stable when other entities are despawned and respawned" in {
    val store = createStore()
    val first = store.spawn(House, space)
    val second = store.spawn(House, space)
    val third = store.spawn(House, space)

    store.set(column = House.population, id = first, value = 1)
    store.set(column = House.population, id = second, value = 2)
    store.set(column = House.resident, id = second, value = first)
    store.set(column = House.population, id = third, value = 3)

    store.despawn(second)
    val fourth = store.spawn(House, space)

    fourth shouldBe EntityId(index = second.index, generation = second.generation + 1)
    store.get(House.population, first) shouldBe 1
    store.get(House.population, third) shouldBe 3
    store.get(House.population, fourth) shouldBe 0
    store.get(House.resident, fourth) shouldBe EntityId.Empty
    an[IllegalArgumentException] should be thrownBy store.get(House.population, second)
  }

  it should "provide the type and space of entities" in {
    val store = createStore()
    val house = store.spawn(House, SpaceId(1))
    val walker = store.spawn(Walker, SpaceId(2))

    store.typeOf(house) shouldBe House
    store.typeOf(walker) shouldBe Walker
    store.spaceOf(house) shouldBe SpaceId(1)
    store.spaceOf(walker) shouldBe SpaceId(2)
  }

  it should "count entities per type" in {
    val store = createStore()
    val house = store.spawn(House, space)
    store.spawn(House, space)
    store.spawn(Walker, space)

    store.count(House, space) shouldBe 2
    store.count(Walker, space) shouldBe 1
    store.count(Shop, space) shouldBe 0

    store.despawn(house)

    store.count(House, space) shouldBe 1
  }

  it should "visit the entities of a type and space in index order, up to the index limit at the start of the visit" in {
    val store = createStore()
    val first = store.spawn(House, space)
    val walker = store.spawn(Walker, space)
    val second = store.spawn(House, space)
    store.spawn(House, SpaceId(1))
    store.despawn(walker)

    val visited = List.newBuilder[EntityId]
    val spawned = List.newBuilder[EntityId]
    store.foreach(House, space) { house =>
      if (house == first) {
        spawned += store.spawn(House, space)
        spawned += store.spawn(House, space)
      }
      visited += house
    }

    spawned.result().map(_.index) shouldBe List(walker.index, 4)
    visited.result() shouldBe List(first, spawned.result().head, second)
  }

  it should "track which entities are alive" in {
    val store = createStore()
    val house = store.spawn(House, space)

    store.isAlive(house) shouldBe true

    store.despawn(house)

    store.isAlive(house) shouldBe false
  }

  it should "grow past its initial capacity" in {
    val store = EntityStore(EntityTypeRegistry(TestEntityTypes.all), initialCapacity = 1)
    val houses = List.fill(5)(store.spawn(House, space))
    val walkers = List.fill(3)(store.spawn(Walker, space))

    houses.zipWithIndex.foreach((house, position) => store.set(column = House.population, id = house, value = position))
    walkers.zipWithIndex.foreach((walker, position) => store.set(column = Walker.steps, id = walker, value = position * 10))

    houses.map(store.get(House.population, _)) shouldBe List(0, 1, 2, 3, 4)
    walkers.map(store.get(Walker.steps, _)) shouldBe List(0, 10, 20)
    walkers.map(_.index) shouldBe List(5, 6, 7)
  }

  it should "reject columns of other entity types" in {
    val store = createStore()
    val walker = store.spawn(Walker, space)

    an[IllegalArgumentException] should be thrownBy store.get(House.population, walker)
    an[IllegalArgumentException] should be thrownBy store.set(column = House.population, id = walker, value = 1)
  }

  it should "reject entities that are not alive" in {
    val store = createStore()
    val house = store.spawn(House, space)

    store.despawn(house)

    an[IllegalArgumentException] should be thrownBy store.despawn(house)
    an[IllegalArgumentException] should be thrownBy store.typeOf(house)
    an[IllegalArgumentException] should be thrownBy store.spaceOf(house)
    an[IllegalArgumentException] should be thrownBy store.set(column = House.population, id = house, value = 1)
    an[IllegalArgumentException] should be thrownBy store.get(House.population, EntityId.Empty)
  }

  it should "reject entity types that are not registered" in {
    val store = EntityStore(EntityTypeRegistry(Seq(House)), initialCapacity = 4)

    an[IllegalArgumentException] should be thrownBy store.spawn(Walker, space)
    an[IllegalArgumentException] should be thrownBy store.count(Walker, space)
  }

  it should "reject non-positive initial capacities" in {
    an[IllegalArgumentException] should be thrownBy EntityStore(EntityTypeRegistry(TestEntityTypes.all), initialCapacity = 0)
  }

  private val space = SpaceId(0)

  private def createStore(): EntityStore = EntityStore(EntityTypeRegistry(TestEntityTypes.all), initialCapacity = 4)
}
