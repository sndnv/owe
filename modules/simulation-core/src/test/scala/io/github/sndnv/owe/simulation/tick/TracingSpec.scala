package io.github.sndnv.owe.simulation.tick

import io.github.sndnv.owe.api.core.SpaceId
import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.entity.WakeRequest
import io.github.sndnv.owe.api.input.Command
import io.github.sndnv.owe.api.input.CoreAction
import io.github.sndnv.owe.api.input.InputAction
import io.github.sndnv.owe.api.input.Payload
import io.github.sndnv.owe.api.input.PlayerId
import io.github.sndnv.owe.api.system.SystemStage
import io.github.sndnv.owe.simulation.tick.RunnerFixture.Note
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.immutable.SortedSet
import scala.collection.mutable

class TracingSpec extends AnyFlatSpec with Matchers {
  import TracingSpec.Recorder
  import TracingSpec.Run
  import TracingSpec.Scenario

  "A TickRunner" should "trace messages, commands, timers, system wakes, spawns and despawns of traced entities" in {
    val house = EntityId(index = 0, generation = 0)
    val shop = EntityId(index = 1, generation = 0)
    val spawned = EntityId(index = 3, generation = 0)
    val command = Command(TracingSpec.action)

    scenario(partitions = 1)(_.house, _.shop).events shouldBe Vector(
      0L -> TraceEvent(entity = house, kind = TraceEvent.Kind.Spawned, other = spawned, detail = "silent"),
      0L -> TraceEvent(entity = house, kind = TraceEvent.Kind.Wake, reason = Some(TraceEvent.Reason.Timer), detail = "3"),
      0L -> TraceEvent(entity = house, kind = TraceEvent.Kind.MessageOut, other = shop, detail = "Note(order)"),
      0L -> TraceEvent(entity = shop, kind = TraceEvent.Kind.MessageIn, detail = command.toString),
      0L -> TraceEvent(entity = shop, kind = TraceEvent.Kind.MessageIn, other = house, detail = "Note(order)"),
      0L -> TraceEvent(entity = shop, kind = TraceEvent.Kind.Wake, reason = Some(TraceEvent.Reason.Command)),
      0L -> TraceEvent(entity = shop, kind = TraceEvent.Kind.Wake, reason = Some(TraceEvent.Reason.Message)),
      0L -> TraceEvent(entity = shop, kind = TraceEvent.Kind.Despawned),
      1L -> TraceEvent(entity = house, kind = TraceEvent.Kind.Wake, reason = Some(TraceEvent.Reason.System)),
      2L -> TraceEvent(entity = house, kind = TraceEvent.Kind.MessageOut, other = shop, detail = "Note(late)")
    )
  }

  it should "trace nothing about entities it does not trace and the same for every partition count" in {
    val traced = (1 to 4).map(partitions => scenario(partitions)(_.house, _.shop))
    val idle = scenario(partitions = 1)(_.idle)
    val none = scenario(partitions = 1)()

    traced.map(_.events).distinct.size shouldBe 1
    idle.events shouldBe Vector.empty
    none.events shouldBe Vector.empty
    (traced.map(_.trace) ++ Vector(idle.trace, none.trace)).distinct.size shouldBe 1
  }

  it should "trace the timers of every type in a phase in entity order for every partition count" in {
    val runs = (1 to 4).map { partitions =>
      val fixture = RunnerFixture(partitions = partitions)
      import fixture.House
      import fixture.Shop
      import fixture.create
      import fixture.onUpdate
      import fixture.runner
      val entities = Seq(create(House), create(Shop), create(House), create(Shop))
      onUpdate = (_, _) => WakeRequest.at(Tick(2L))
      val recorder = Recorder(SortedSet.from(entities))
      runner.run(Tick(0L), recorder)
      entities -> recorder.events
    }
    val (entities, events) = runs.head

    runs.distinct.size shouldBe 1
    events shouldBe entities.sorted.map { entity =>
      0L -> TraceEvent(entity = entity, kind = TraceEvent.Kind.Wake, reason = Some(TraceEvent.Reason.Timer), detail = "2")
    }
  }

  "A TickObserver" should "trace no entities unless it lists them" in {
    TickObserver.Silent.traced shouldBe SortedSet.empty[EntityId]
    TickObserver.Silent.trace(
      tick = Tick(0L),
      event = TraceEvent(entity = EntityId(index = 0, generation = 0), kind = TraceEvent.Kind.Wake)
    ) shouldBe (())
  }

  private def scenario(partitions: Int)(traced: (Scenario => EntityId)*): Run = {
    val fixture = RunnerFixture(partitions = partitions)
    import fixture.House
    import fixture.Shop
    import fixture.Silent
    import fixture.TestSystem
    import fixture.create
    import fixture.onReceive
    import fixture.onUpdate
    import fixture.runner
    import fixture.systems
    val house = create(House)
    val shop = create(Shop, WakeRequest.OnMessage)
    val idle = create(Silent, WakeRequest.Never)
    onUpdate = (entityType, context) =>
      if ((entityType eq House) && context.tick.value == 0L) {
        context.send(shop, Note("order"))
        context.spawn(Silent, WakeRequest.Never)(_ => ())
        WakeRequest.at(Tick(3L))
      } else {
        context.send(shop, Note("late"))
        WakeRequest.Never
      }
    onReceive = (_, context, _, message) => if (message == Note("order")) context.despawn()
    systems = Seq(TestSystem("waker", SystemStage.End)(context => if (context.tick.value == 1L) context.wake(house)))
    runner.enqueueCommand(shop, Command(TracingSpec.action))
    val ids = Scenario(house = house, shop = shop, idle = idle)
    val recorder = Recorder(SortedSet.from(traced.map(_(ids))))
    (0 until 4).foreach(tick => runner.run(Tick(tick.toLong), recorder))
    Run(events = recorder.events, trace = fixture.trace.toList)
  }
}

object TracingSpec {
  val action: InputAction = InputAction(
    tick = Tick(0L),
    player = PlayerId(0),
    sequence = 1L,
    space = SpaceId(0),
    payload = Payload.Core(CoreAction.Undo(1L))
  )

  def everyone(entities: Int, generations: Int = 4): SortedSet[EntityId] =
    SortedSet.from(
      for {
        index <- 0 until entities
        generation <- 0 until generations
      } yield EntityId(index = index, generation = generation)
    )

  final case class Scenario(house: EntityId, shop: EntityId, idle: EntityId)

  final case class Run(events: Vector[(Long, TraceEvent)], trace: List[String])

  final class Recorder(override val traced: SortedSet[EntityId]) extends TickObserver {
    private val recorded: mutable.ArrayBuffer[(Long, TraceEvent)] = mutable.ArrayBuffer.empty

    def events: Vector[(Long, TraceEvent)] = recorded.toVector

    override def started(space: SpaceId, stage: TickStage): Unit = ()

    override def finished(space: SpaceId, stage: TickStage, count: Int): Unit = ()

    override def trace(tick: Tick, event: TraceEvent): Unit = recorded += (tick.value -> event)
  }
}
