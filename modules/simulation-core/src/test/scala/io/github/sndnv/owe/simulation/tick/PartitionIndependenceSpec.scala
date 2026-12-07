package io.github.sndnv.owe.simulation.tick

import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.entity.WakeRequest
import io.github.sndnv.owe.api.event.Event
import io.github.sndnv.owe.api.map.MapSize
import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.api.random.RandomPurpose
import io.github.sndnv.owe.api.system.SimulationSystem
import io.github.sndnv.owe.api.system.SystemStage
import io.github.sndnv.owe.api.system.SystemView
import io.github.sndnv.owe.simulation.map.MapContent
import io.github.sndnv.owe.simulation.map.MapStore
import io.github.sndnv.owe.simulation.map.TestLayers
import io.github.sndnv.owe.simulation.tick.RunnerFixture.Note
import io.github.sndnv.owe.simulation.tick.RunnerFixture.Signal
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class PartitionIndependenceSpec extends AnyFlatSpec with Matchers {
  import PartitionIndependenceSpec.Arrived

  "A TickRunner" should "produce the same results for any number of partitions" in {
    val expected = scenario(partitions = 1)

    (2 to 5).foreach { partitions =>
      withClue(s"partitions = [$partitions]") {
        scenario(partitions) shouldBe expected
      }
    }
  }

  it should "run a scenario that exercises updates, messages, spawns and deaths" in {
    val (trace, counts) = scenario(partitions = 1)

    trace.size should be > 1000
    trace.count(_.startsWith("receive")) should be > 100
    trace.count(_.contains(" walker ")) should be > 100
    trace.count(line => line.startsWith("handle observer") && line.contains("Signal(census")) shouldBe 50
    trace.count(_.startsWith("handle tally")) should be > 100
    counts("shop") should be < 4
    trace.count(line => line.startsWith("handle") && line.contains(": Arrived(")) should be > 0
  }

  private def scenario(partitions: Int): (List[String], Map[String, Int]) = {
    val fixture = RunnerFixture(partitions = partitions, seed = 7L)
    import fixture.Ground
    import fixture.House
    import fixture.Shop
    import fixture.TestHandler
    import fixture.TestSystem
    import fixture.Walker
    import fixture.create
    import fixture.handlers
    import fixture.onReceive
    import fixture.onUpdate
    import fixture.runTicks
    import fixture.space
    import fixture.store
    import fixture.systems
    import fixture.trace

    val purpose = RandomPurpose("scenario")
    fixture.mapStore = Some(MapStore(MapContent.flat(MapSize(width = 8, height = 2)), TestLayers.registry))
    val shops = (0 until 4).map(_ => create(Shop))
    val houses = (0 until 6).map { position =>
      val house = create(House)
      store.set(column = House.peer, id = house, value = shops(position % shops.size))
      house
    }
    val grounds = (0 until 6).map { position =>
      val ground = create(Ground)
      store.set(column = Ground.peer, id = ground, value = houses(position))
      ground
    }

    systems = Seq(
      TestSystem("levy", SystemStage.Start) { context =>
        context.foreach(Ground)(ground =>
          context.set(column = Ground.score, entity = ground, value = (context.tick.value % 5L).toInt)
        )
        context.set(
          layer = TestLayers.count,
          tile = TileCoordinate(x = (context.tick.value % 8L).toInt, y = 0),
          value = (context.tick.value % 7L).toInt
        )
      },
      new SimulationSystem[(Int, Int)](name = "census", stage = SystemStage.End, cadence = 4L, offset = 1L) {
        override def compute(context: SystemView.Compute): (Int, Int) = {
          var total = 0
          context.foreach(House)(house => total += context.get(House.value, house))
          (total, context.random(purpose).nextInt(context.count(House)))
        }

        override def commit(context: SystemView.Commit, result: (Int, Int)): Unit = {
          val (total, picked) = result
          var position = 0
          context.foreach(House) { house =>
            context.set(column = House.score, entity = house, value = total % 97)
            if (position == picked) context.wake(house)
            position += 1
          }
          context.emit(Signal(s"census $total"))
        }
      }
    )
    handlers = Seq(
      TestHandler("tally") { (context, event) =>
        event match {
          case Arrived(home) if context.isAlive(home) =>
            context.set(column = House.score, entity = home, value = context.get(House.score, home) + 1)
          case _ => ()
        }
      },
      TestHandler("observer")()
    )

    onUpdate = (entityType, context) => {
      val random = context.random(purpose)
      val next = context.tick.value + 1L
      entityType match {
        case Ground =>
          val tile = TileCoordinate(x = context.self.index % 8, y = 0)
          context.set(Ground.value, context.get(Ground.value) + 1 + context.get(TestLayers.count, tile))
          if (random.nextInt(3) == 0 || context.get(Ground.score) == 0) context.send(context.get(Ground.peer), Note("rain"))
          WakeRequest.at(Tick(next + random.nextInt(4).toLong))
        case House =>
          context.set(House.value, context.get(House.value) + 1)
          if (context.get(House.score) % 2 == 1) {
            context.send(context.get(House.peer), Note("extra"))
            context.emit(Signal(s"odd ${context.self.index}"))
          }
          if (random.nextInt(4) == 0) {
            val home = context.self
            val budget = 1 + random.nextInt(6)
            context.spawn(Walker, WakeRequest.at(Tick(next))) { walker =>
              walker.set(Walker.peer, home)
              walker.set(Walker.value, budget)
            }
          }
          if (random.nextBoolean()) context.send(context.get(House.peer), Note("order"))
          WakeRequest.at(Tick(next + random.nextInt(3).toLong))
        case Shop =>
          context.emit(Signal(s"restock ${context.self.index}"))
          WakeRequest.OnMessage
        case _ =>
          val home = context.get(Walker.peer)
          val budget = context.get(Walker.value) - 1
          context.set(Walker.value, budget)
          if (context.isAlive(home)) context.send(home, Note(s"visit ${context.get(House.value, home)}"))
          if (budget <= 0) {
            context.despawn()
            context.emit(Arrived(home))
          }
          WakeRequest.at(Tick(next))
      }
    }

    onReceive = (entityType, context, _, _) => {
      if (entityType == Shop) {
        context.set(Shop.value, context.get(Shop.value) + 1)
        if (context.get(Shop.value) > 25) context.despawn()
      } else context.set(House.value, context.get(House.value) + 2)
    }

    runTicks(0 until 200)

    val counts =
      Map("shop" -> store.count(Shop, space), "house" -> store.count(House, space), "walker" -> store.count(Walker, space))
    val houseStates =
      houses.map(house => s"house ${house.index} ${store.get(House.value, house)} ${store.get(House.score, house)}")
    val groundStates = grounds.map(ground => s"ground ${ground.index} ${store.get(Ground.value, ground)}")
    (trace.toList ++ houseStates ++ groundStates ++ fixture.mapStore.map(_.state.toString), counts)
  }
}

object PartitionIndependenceSpec {
  final case class Arrived(home: EntityId) extends Event
}
