package io.github.sndnv.owe.simulation

import io.github.sndnv.owe.api.core.FactionId
import io.github.sndnv.owe.api.core.SpaceId
import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.effect.AreaEffect
import io.github.sndnv.owe.api.entity.EntityContext
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.entity.EntityType
import io.github.sndnv.owe.api.entity.Phase
import io.github.sndnv.owe.api.entity.SpawnContext
import io.github.sndnv.owe.api.entity.WakeRequest
import io.github.sndnv.owe.api.event.EventHandler
import io.github.sndnv.owe.api.input.ActionHandler
import io.github.sndnv.owe.api.input.CoreAction
import io.github.sndnv.owe.api.input.InputAction
import io.github.sndnv.owe.api.input.Outcome
import io.github.sndnv.owe.api.input.Payload
import io.github.sndnv.owe.api.input.PlayerId
import io.github.sndnv.owe.api.input.Rejection
import io.github.sndnv.owe.api.map.Footprint
import io.github.sndnv.owe.api.map.MapSize
import io.github.sndnv.owe.api.map.Orientation
import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.api.map.TileLayer
import io.github.sndnv.owe.api.map.TileOffset
import io.github.sndnv.owe.api.map.TileRectangle
import io.github.sndnv.owe.api.module.EngineApi
import io.github.sndnv.owe.api.module.GameModule
import io.github.sndnv.owe.api.module.ModuleId
import io.github.sndnv.owe.api.module.migration.ColumnState
import io.github.sndnv.owe.api.module.migration.ModuleMigration
import io.github.sndnv.owe.api.movement.CostProfile
import io.github.sndnv.owe.api.movement.MovementLayer
import io.github.sndnv.owe.api.movement.PathingSettings
import io.github.sndnv.owe.api.movement.Transition
import io.github.sndnv.owe.api.placement.Candidate
import io.github.sndnv.owe.api.placement.DemolitionPlan
import io.github.sndnv.owe.api.placement.Placement
import io.github.sndnv.owe.api.placement.PlacementCondition
import io.github.sndnv.owe.api.placement.PlacementHandler
import io.github.sndnv.owe.api.placement.PlacementPlan
import io.github.sndnv.owe.api.placement.UndoPlan
import io.github.sndnv.owe.api.placement.UndoSettings
import io.github.sndnv.owe.api.random.RandomPurpose
import io.github.sndnv.owe.api.system.SimulationSystem
import io.github.sndnv.owe.api.system.SystemView
import io.github.sndnv.owe.simulation.map.MapContent
import org.scalactic.source.Position
import org.scalatest.Assertion
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.immutable.SortedMap
import scala.collection.mutable

class SimulationCompoundSpec extends AnyFlatSpec with Matchers {
  import SimulationCompoundSpec.Sanctum

  "A Simulation" should "place atomic structures with all of their slots filled" in {
    val module = Sanctum()
    val simulation = create(module)

    submit(simulation, place(sequence = 1L, entityType = module.Temple, x = 2, y = 2)) shouldBe List(Outcome.Accepted)

    val temple = simulation.inspect(mapped)(_.occupant(TileCoordinate(x = 2, y = 2)))
    val (statue, altar) =
      simulation.inspect(mapped)(view =>
        (view.occupant(TileCoordinate(x = 2, y = 4)), view.occupant(TileCoordinate(x = 4, y = 4)))
      )
    simulation.inspect(mapped) { view =>
      (
        view.childrenOf(temple),
        Seq(statue, altar).map(view.placementOf(_)).map(placed => (placed.parent, placed.slot, placed.orientation)),
        view.childrenOf(altar)
      )
    } shouldBe (Vector(statue, altar), Seq((temple, 0, Orientation.Rotated0), (temple, 1, Orientation.Rotated0)), Vector.empty)
    module.trace.toList shouldBe List(
      "plan sanctum.temple 1",
      "init sanctum.temple None",
      s"init sanctum.statue Some((${temple.value},0))",
      s"init sanctum.altar Some((${temple.value},1))",
      "placed 1"
    )

    submit(simulation, undo(2L, target = 1L)) shouldBe List(Outcome.Accepted)

    simulation.inspect(mapped)(view => Seq(temple, statue, altar).map(view.isAlive)) shouldBe Seq(false, false, false)
  }

  it should "rotate the slots of atomic structures with their parent" in {
    val module = Sanctum()
    val simulation = create(module)
    val origin = TileCoordinate(x = 10, y = 2)
    val slots = module.Temple.placement.toVector.flatMap(_.oriented(variant = 0, Orientation.Rotated90).slots)

    submit(
      simulation,
      place(sequence = 1L, entityType = module.Temple, x = origin.x, y = origin.y, orientation = Some(Orientation.Rotated90))
    ) shouldBe List(Outcome.Accepted)

    simulation.inspect(mapped) { view =>
      val temple = view.occupant(origin)
      view.childrenOf(temple).map(child => view.placementOf(child)).map(placed => (placed.origin, placed.orientation))
    } shouldBe slots.zip(Vector(Orientation.Rotated0, Orientation.Rotated90)).map { (slot, orientation) =>
      (TileCoordinate(x = origin.x + slot.offset.dx, y = origin.y + slot.offset.dy), orientation)
    }
  }

  it should "reject atomic structures whose children cannot be placed" in {
    val module = Sanctum()
    val simulation = create(module)
    submit(simulation, place(sequence = 1L, entityType = module.Statue, x = 4, y = 4)): Unit

    submit(
      simulation,
      place(sequence = 2L, entityType = module.Temple, x = 2, y = 2, orientation = Some(Orientation.Rotated0)),
      place(sequence = 3L, entityType = module.Temple, x = 6, y = mapSize.height - 2),
      place(sequence = 4L, entityType = module.Obelisk, x = 10, y = 10)
    ) shouldBe List(
      Outcome.Rejected(Rejection.Engine.PlacementBlocked("free")),
      Outcome.Rejected(Rejection.Engine.PlacementBlocked("in-bounds")),
      Outcome.Rejected(Rejection.Engine.PlacementBlocked("free"))
    )
    simulation.inspect(mapped)(view => module.entityTypes.map(view.count)) shouldBe Seq(0, 0, 1, 0, 0, 0, 1, 0, 0)
  }

  it should "keep the children of atomic structures on the largest maps" in {
    val last = MapSize.MaxDimension - 1
    Seq(
      (MapSize(width = MapSize.MaxDimension, height = 16), (last - 1, 2), (last, 6)),
      (MapSize(width = 16, height = MapSize.MaxDimension), (2, last - 1), (6, last))
    ).foreach { (size, accepted, rejected) =>
      val module = Sanctum()
      val simulation = Simulation.create(
        module = module,
        seed = 11L,
        spaces = Seq(mapped),
        settings = settings,
        maps = SortedMap(mapped -> MapContent.flat(size))
      )

      submit(
        simulation,
        place(sequence = 1L, entityType = module.Gate, x = accepted._1, y = accepted._2),
        place(sequence = 2L, entityType = module.Gate, x = rejected._1, y = rejected._2)
      ) shouldBe
        List(Outcome.Accepted, Outcome.Rejected(Rejection.Engine.PlacementBlocked("in-bounds")))
      simulation.inspect(mapped)(view =>
        view.childrenOf(view.occupant(TileCoordinate(x = accepted._1, y = accepted._2))).size
      ) shouldBe 1
    }
  }

  it should "pack atomic structures in lines and areas" in {
    val module = Sanctum()
    val simulation = create(module)

    submit(
      simulation,
      InputAction(
        tick = Tick(0L),
        player = player,
        sequence = 1L,
        space = mapped,
        payload = Payload.Core(
          CoreAction.PlaceArea(
            entityType = module.Temple.name,
            area = TileRectangle(origin = TileCoordinate(x = 0, y = 0), width = 8, height = 6)
          )
        )
      )
    ) shouldBe List(Outcome.Accepted)

    val (temples, children) = simulation.inspect { mapped } { view =>
      val found = Vector.newBuilder[EntityId]
      view.foreach(module.Temple)(found += _)
      (found.result(), found.result().map(view.childrenOf(_).size))
    }
    temples.size should be >= 2
    children shouldBe temples.map(_ => 2)
    simulation.inspect(mapped)(view => (view.count(module.Statue), view.count(module.Altar))) shouldBe (
      temples.size,
      temples.size
    )
    steppedConsistently(simulation)
  }

  it should "place atomic structures from maps" in {
    val module = Sanctum()
    val structure = MapContent.Structure(
      entityType = "sanctum.temple",
      origin = TileCoordinate(x = 2, y = 2),
      orientation = Orientation.Rotated0,
      variant = 0,
      faction = FactionId(3)
    )
    val simulation = create(module, Vector(structure))

    simulation.inspect(mapped) { view =>
      val temple = view.occupant(TileCoordinate(x = 2, y = 2))
      view.childrenOf(temple).map(view.placementOf(_).faction)
    } shouldBe Vector(FactionId(3), FactionId(3))
    an[IllegalArgumentException] should be thrownBy create(
      Sanctum(),
      Vector(
        structure,
        structure.copy(entityType = "sanctum.statue", origin = TileCoordinate(x = 12, y = 4)),
        structure.copy(origin = TileCoordinate(x = 12, y = 2))
      )
    )
  }

  it should "place children into the slots of placed parents" in {
    val module = Sanctum()
    val simulation = create(module)
    val pilgrim = simulation.snapshot().entityTypes.find(_.name == module.Pilgrim.name).toVector.flatMap(_.entities).head
    submit(
      simulation,
      place(sequence = 1L, entityType = module.Forum, x = 2, y = 10),
      place(sequence = 2L, entityType = module.Statue, x = 4, y = 11)
    ): Unit
    val forum = simulation.inspect(mapped)(_.occupant(TileCoordinate(x = 2, y = 10)))
    def slotted(
      sequence: Long,
      entityType: EntityType,
      x: Int,
      y: Int,
      parent: EntityId,
      index: Int,
      orientation: Option[Orientation] = None
    ) =
      place(
        sequence = sequence,
        entityType = entityType,
        x = x,
        y = y,
        orientation = orientation,
        slot = Some(CoreAction.Slot(parent, index))
      )

    submit(
      simulation,
      slotted(sequence = 3L, entityType = module.Statue, x = 4, y = 10, parent = forum, index = 0),
      slotted(
        sequence = 4L,
        entityType = module.Altar,
        x = 4,
        y = 10,
        parent = forum,
        index = 0,
        orientation = Some(Orientation.Mirrored0)
      ),
      slotted(
        sequence = 5L,
        entityType = module.Altar,
        x = 4,
        y = 10,
        parent = EntityId(index = 40, generation = 0),
        index = 0
      ),
      slotted(sequence = 6L, entityType = module.Altar, x = 4, y = 10, parent = pilgrim, index = 0),
      slotted(sequence = 7L, entityType = module.Altar, x = 4, y = 10, parent = forum, index = 2),
      slotted(sequence = 8L, entityType = module.Altar, x = 5, y = 10, parent = forum, index = 0),
      slotted(sequence = 9L, entityType = module.Altar, x = 2, y = 12, parent = forum, index = 1),
      slotted(sequence = 10L, entityType = module.Altar, x = 4, y = 10, parent = forum, index = 0),
      slotted(sequence = 11L, entityType = module.Statue, x = 4, y = 10, parent = forum, index = 0),
      slotted(sequence = 12L, entityType = module.Altar, x = 4, y = 10, parent = forum, index = 0)
    ) shouldBe List(
      Outcome.Rejected(Rejection.Engine.SlotNotAllowed),
      Outcome.Rejected(Rejection.Engine.OrientationNotAllowed),
      Outcome.Rejected(Rejection.Engine.UnknownSlot),
      Outcome.Rejected(Rejection.Engine.UnknownSlot),
      Outcome.Rejected(Rejection.Engine.UnknownSlot),
      Outcome.Rejected(Rejection.Engine.UnknownSlot),
      Outcome.Accepted,
      Outcome.Accepted,
      Outcome.Rejected(Rejection.Engine.SlotNotAllowed),
      Outcome.Rejected(Rejection.Engine.SlotTaken)
    )
    simulation.inspect(mapped) { view =>
      view.childrenOf(forum).map(view.placementOf(_)).map(placed => (placed.origin, placed.slot, placed.parent))
    } shouldBe Vector((TileCoordinate(x = 4, y = 10), 0, forum), (TileCoordinate(x = 2, y = 12), 1, forum))
    submit(
      simulation,
      place(
        sequence = 13L,
        entityType = module.Candle,
        x = 4,
        y = 11,
        slot = Some(CoreAction.Slot(simulation.inspect(mapped)(_.occupant(TileCoordinate(x = 4, y = 10))), 0))
      )
    ) shouldBe
      List(Outcome.Rejected(Rejection.Engine.PlacementBlocked("free")))
    steppedConsistently(simulation)
  }

  it should "cascade demolitions to the children of a structure" in {
    val module = Sanctum()
    val simulation = create(module)
    val (forum, altar, candle) = compound(simulation, module)

    submit(simulation, demolish(sequence = 9L, x = 2, y = 10, width = 2, height = 2)) shouldBe List(Outcome.Accepted)

    simulation.inspect(mapped)(view => Seq(forum, altar, candle).map(view.isAlive)) shouldBe Seq(false, false, false)
    module.trace.toList.last shouldBe "demolish 3"
    steppedConsistently(simulation)
  }

  it should "orphan the children of a structure when demolishing it" in {
    val module = Sanctum(policy = Placement.Demolition.Orphan)
    val simulation = create(module)
    val (forum, altar, candle) = compound(simulation, module)

    submit(simulation, demolish(sequence = 9L, x = 2, y = 10, width = 2, height = 2)) shouldBe List(Outcome.Accepted)

    simulation.inspect(mapped) { view =>
      (
        Seq(forum, altar, candle).map(view.isAlive),
        view.placementOf(altar).parent,
        view.placementOf(altar).slot,
        view.childrenOf(altar)
      )
    } shouldBe (Seq(false, true, true), EntityId.Empty, 0, Vector(candle))
    steppedConsistently(simulation)
  }

  it should "forbid demolishing structures that would lose their children" in {
    val module = Sanctum(policy = Placement.Demolition.Forbid)
    val simulation = create(module)
    val (forum, altar, candle) = compound(simulation, module)
    submit(
      simulation,
      place(
        sequence = 4L,
        entityType = module.Statue,
        x = 2,
        y = 12,
        slot = Some(CoreAction.Slot(forum, 1))
      )
    ) shouldBe List(Outcome.Accepted)
    val statue = simulation.inspect(mapped)(_.occupant(TileCoordinate(x = 2, y = 12)))

    submit(
      simulation,
      demolish(sequence = 5L, x = 2, y = 10, width = 2, height = 2),
      demolish(sequence = 6L, x = 2, y = 10, width = 2, height = 3),
      demolish(sequence = 7L, x = 2, y = 10, width = 4, height = 3)
    ) shouldBe List(
      Outcome.Rejected(Rejection.Engine.HasChildren),
      Outcome.Rejected(Rejection.Engine.HasChildren),
      Outcome.Accepted
    )

    simulation
      .inspect(mapped)(view => Seq(forum, altar, candle, statue).map(view.isAlive)) shouldBe Seq(false, false, false, false)
  }

  it should "relink the children of structures restored by undo" in {
    val module = Sanctum()
    val simulation = create(module)

    val removed = compound(simulation, module)

    submit(simulation, demolish(sequence = 9L, x = 2, y = 10, width = 2, height = 2), undo(10L, target = 9L)) shouldBe
      List(Outcome.Accepted, Outcome.Accepted)

    simulation.inspect(mapped) { view =>
      val forum = view.occupant(TileCoordinate(x = 2, y = 10))
      val altar = view.occupant(TileCoordinate(x = 4, y = 10))
      val candle = view.occupant(TileCoordinate(x = 4, y = 11))
      Seq(forum, altar, candle).intersect(Seq(removed._1, removed._2, removed._3)) shouldBe empty
      (view.childrenOf(forum), view.childrenOf(altar), view.placementOf(altar).parent, view.placementOf(candle).parent) shouldBe
        (Vector(altar), Vector(candle), forum, altar)
    }
    steppedConsistently(simulation)
  }

  it should "restore children into their slot only while their parent is alive" in {
    val module = Sanctum()
    val simulation = create(module)
    val (forum, altar, _) = compound(simulation, module)

    submit(simulation, demolish(sequence = 9L, x = 4, y = 11, width = 1, height = 1), undo(10L, target = 9L)) shouldBe
      List(Outcome.Accepted, Outcome.Accepted)
    val relinked = simulation.inspect(mapped)(_.childrenOf(altar))
    submit(
      simulation,
      demolish(sequence = 11L, x = 4, y = 10, width = 2, height = 1),
      demolish(sequence = 12L, x = 2, y = 10, width = 2, height = 2),
      undo(13L, target = 11L)
    ) shouldBe
      List(Outcome.Accepted, Outcome.Accepted, Outcome.Accepted)

    relinked.size shouldBe 1
    simulation.inspect(mapped) { view =>
      val restored = view.occupant(TileCoordinate(x = 4, y = 10))
      (view.isAlive(forum), view.placementOf(restored).parent, view.childrenOf(restored).size)
    } shouldBe (false, EntityId.Empty, 1)
    steppedConsistently(simulation)
  }

  it should "keep children indexed through footprint changes and restores" in {
    val module = Sanctum()
    val simulation = create(module)
    val (forum, _, _) = compound(simulation, module)
    submit(
      simulation,
      place(
        sequence = 9L,
        entityType = module.Statue,
        x = 2,
        y = 12,
        slot = Some(CoreAction.Slot(forum, 1))
      )
    ): Unit
    val statue = simulation.inspect(mapped)(_.occupant(TileCoordinate(x = 2, y = 12)))
    module.growing = true

    simulation.step()

    simulation.inspect(mapped)(view => (view.placementOf(statue).variant, view.childrenOf(forum).last)) shouldBe (1, statue)
    steppedConsistently(simulation)
    val state = simulation.snapshot()
    val duplicated = state.copy(entityTypes = state.entityTypes.map { entityType =>
      entityType.copy(columns = entityType.columns.map {
        case ColumnState.IntValues("owe.slot", values) if entityType.name == "sanctum.statue" =>
          ColumnState.IntValues("owe.slot", values.map(_ => 0))
        case other => other
      })
    })
    an[IllegalArgumentException] should be thrownBy Simulation.restore(
      module = Sanctum(),
      state = duplicated,
      settings = settings
    )
  }

  it should "reject undoing the placement of a parent whose slots were filled later" in {
    val module = Sanctum()
    val simulation = create(module)
    val (forum, altar, candle) = compound(simulation, module)

    simulation.probe(space = mapped, player = player, action = CoreAction.Undo(1L)).outcome shouldBe
      Outcome.Rejected(Rejection.Engine.UndoTargetChanged)
    submit(simulation, undo(4L, target = 1L)) shouldBe List(Outcome.Rejected(Rejection.Engine.UndoTargetChanged))
    submit(simulation, undo(5L, target = 3L), undo(6L, target = 2L), undo(7L, target = 1L)) shouldBe
      List(Outcome.Accepted, Outcome.Accepted, Outcome.Accepted)
    simulation.inspect(mapped)(view => Seq(forum, altar, candle).map(view.isAlive)) shouldBe Seq(false, false, false)
  }

  it should "apply the demolish policy of parents that their module despawns" in {
    def despawned(policy: Placement.Demolition): (Simulation, EntityId, EntityId, EntityId) = {
      val module = Sanctum(policy)
      val simulation = create(module)
      val (forum, altar, candle) = compound(simulation, module)
      module.requests(forum.value) = _.despawn()
      simulation.step()
      steppedConsistently(simulation)
      (simulation, forum, altar, candle)
    }

    val (cascaded, forum, altar, candle) = despawned(Placement.Demolition.Cascade)
    cascaded.inspect(mapped)(view => Seq(forum, altar, candle).map(view.isAlive)) shouldBe Seq(false, false, false)
    Seq(Placement.Demolition.Orphan, Placement.Demolition.Forbid).foreach { policy =>
      val (simulation, forum, altar, candle) = despawned(policy)
      simulation.inspect(mapped) { view =>
        (Seq(forum, altar, candle).map(view.isAlive), view.placementOf(altar).parent, view.childrenOf(altar))
      } shouldBe (Seq(false, true, true), EntityId.Empty, Vector(candle))
    }
  }

  it should "apply the demolish policy of parents absorbed by a merge" in {
    def merged(policy: Placement.Demolition): (Simulation, EntityId, EntityId, EntityId, EntityId) = {
      val module = Sanctum(policy)
      val simulation = create(module)
      submit(
        simulation,
        place(sequence = 1L, entityType = module.Forum, x = 2, y = 10),
        place(sequence = 2L, entityType = module.Forum, x = 2, y = 12)
      ) shouldBe
        List(Outcome.Accepted, Outcome.Accepted)
      val (first, second) =
        simulation.inspect(mapped)(view =>
          (view.occupant(TileCoordinate(x = 2, y = 10)), view.occupant(TileCoordinate(x = 2, y = 12)))
        )
      submit(
        simulation,
        place(
          sequence = 3L,
          entityType = module.Altar,
          x = 4,
          y = 12,
          slot = Some(CoreAction.Slot(second, 0))
        )
      ) shouldBe List(Outcome.Accepted)
      val altar = simulation.inspect(mapped)(_.occupant(TileCoordinate(x = 4, y = 12)))
      submit(
        simulation,
        place(
          sequence = 4L,
          entityType = module.Candle,
          x = 4,
          y = 13,
          slot = Some(CoreAction.Slot(altar, 0))
        )
      ) shouldBe List(Outcome.Accepted)
      val candle = simulation.inspect(mapped)(_.occupant(TileCoordinate(x = 4, y = 13)))
      module.requests(first.value) = _.merge(Vector(second), variant = 2)((_, _) => ())
      simulation.step()
      steppedConsistently(simulation)
      (simulation, first, second, altar, candle)
    }

    val (cascaded, first, second, altar, candle) = merged(Placement.Demolition.Cascade)
    cascaded.inspect(mapped)(view => (view.placementOf(first).variant, Seq(second, altar, candle).map(view.isAlive))) shouldBe
      (2, Seq(false, false, false))
    Seq(Placement.Demolition.Orphan, Placement.Demolition.Forbid).foreach { policy =>
      val (orphaned, kept, absorbed, unlinked, remaining) = merged(policy)
      orphaned.inspect(mapped) { view =>
        (
          view.placementOf(kept).variant,
          Seq(absorbed, unlinked, remaining).map(view.isAlive),
          view.placementOf(unlinked).parent,
          view.childrenOf(unlinked)
        )
      } shouldBe (2, Seq(false, true, true), EntityId.Empty, Vector(remaining))
    }
  }

  it should "unlink children whose slot a footprint change removes" in {
    def grown(variant: Int): (Simulation, EntityId, EntityId, EntityId) = {
      val module = Sanctum()
      val simulation = create(module)
      val (forum, altar, _) = compound(simulation, module)
      submit(
        simulation,
        place(
          sequence = 9L,
          entityType = module.Statue,
          x = 2,
          y = 12,
          slot = Some(CoreAction.Slot(forum, 1))
        )
      ) shouldBe List(Outcome.Accepted)
      val statue = simulation.inspect(mapped)(_.occupant(TileCoordinate(x = 2, y = 12)))
      module.requests(forum.value) = _.grow(variant)
      simulation.step()
      steppedConsistently(simulation)
      (simulation, forum, altar, statue)
    }

    val (lastDropped, forum, altar, statue) = grown(variant = 1)
    lastDropped.inspect(mapped) { view =>
      (view.placementOf(forum).variant, view.childrenOf(forum), view.placementOf(statue).parent, view.placementOf(statue).slot)
    } shouldBe (1, Vector(altar), EntityId.Empty, 0)
    val (allDropped, bare, first, second) = grown(variant = 3)
    allDropped.inspect(mapped) { view =>
      (view.placementOf(bare).variant, view.childrenOf(bare), view.placementOf(first).parent, view.placementOf(second).parent)
    } shouldBe (3, Vector.empty, EntityId.Empty, EntityId.Empty)
    Seq(4, 5).foreach { variant =>
      val (changed, parent, moved, dropped) = grown(variant)
      changed.inspect(mapped) { view =>
        (view.childrenOf(parent), view.placementOf(moved).parent, view.placementOf(dropped).parent)
      } shouldBe (Vector.empty, EntityId.Empty, EntityId.Empty)
    }
  }

  it should "restore children of an undone demolition unlinked when their slot no longer fits" in {
    val module = Sanctum()
    val simulation = create(module)
    val (forum, altar, _) = compound(simulation, module)
    submit(
      simulation,
      place(
        sequence = 9L,
        entityType = module.Statue,
        x = 2,
        y = 12,
        slot = Some(CoreAction.Slot(forum, 1))
      ),
      demolish(sequence = 10L, x = 2, y = 12, width = 1, height = 1)
    ) shouldBe
      List(Outcome.Accepted, Outcome.Accepted)
    module.requests(forum.value) = _.grow(1)
    simulation.step()

    submit(simulation, undo(11L, target = 10L).copy(tick = simulation.tick)) shouldBe List(Outcome.Accepted)
    simulation.inspect(mapped) { view =>
      (view.childrenOf(forum), view.placementOf(view.occupant(TileCoordinate(x = 2, y = 12))).parent)
    } shouldBe (Vector(altar), EntityId.Empty)
    steppedConsistently(simulation)
  }

  it should "reject undoing a corrupted record whose removed entities overlap" in {
    val module = Sanctum()
    val simulation = create(module)
    submit(
      simulation,
      place(sequence = 1L, entityType = module.Statue, x = 10, y = 10),
      demolish(sequence = 2L, x = 10, y = 10, width = 1, height = 1)
    ) shouldBe
      List(Outcome.Accepted, Outcome.Accepted)
    simulation.step()
    val saved = simulation.snapshot()
    val duplicated = saved.copy(spaces = saved.spaces.map { space =>
      space.copy(undo = space.undo.map { record =>
        record.copy(removed = record.removed.map { state =>
          state.copy(
            entities = state.entities ++ state.entities,
            columns = state.columns.map {
              case ColumnState.IntValues(name, values)      => ColumnState.IntValues(name, values ++ values)
              case ColumnState.EntityIdValues(name, values) => ColumnState.EntityIdValues(name, values ++ values)
              case other                                    => other
            }
          )
        })
      })
    })
    val restored = Simulation.restore(module = Sanctum(), state = duplicated, settings = settings)

    restored.submit(Seq(undo(3L, target = 2L).copy(tick = restored.tick))).map(_.outcome) shouldBe
      List(Outcome.Rejected(Rejection.Engine.PlacementBlocked("free")))
  }

  it should "keep and unlink merging children that absorb their parent" in {
    val module = Sanctum()
    val simulation = create(module)
    submit(simulation, place(sequence = 1L, entityType = module.Tower, x = 12, y = 2)) shouldBe List(Outcome.Accepted)
    val parent = simulation.inspect(mapped)(_.occupant(TileCoordinate(x = 12, y = 2)))
    submit(
      simulation,
      place(
        sequence = 2L,
        entityType = module.Tower,
        x = 13,
        y = 2,
        slot = Some(CoreAction.Slot(parent, 0))
      )
    ) shouldBe List(Outcome.Accepted)
    val child = simulation.inspect(mapped)(_.occupant(TileCoordinate(x = 13, y = 2)))
    module.requests(child.value) = _.merge(Vector(parent), variant = 1)((_, _) => ())

    simulation.step()

    simulation.inspect(mapped) { view =>
      (view.isAlive(parent), view.isAlive(child), view.placementOf(child).variant, view.placementOf(child).parent)
    } shouldBe (false, true, 1, EntityId.Empty)
    steppedConsistently(simulation)
  }

  it should "try the other orientations of slotted children when the preferred one is blocked" in {
    def prepared(blockers: Seq[TileCoordinate]): (Sanctum, Simulation, Option[CoreAction.Slot]) = {
      val module = Sanctum()
      val simulation = create(module)
      submit(simulation, place(sequence = 1L, entityType = module.Forum, x = 2, y = 10)) shouldBe List(Outcome.Accepted)
      blockers.zipWithIndex.foreach { (tile, position) =>
        submit(simulation, place(sequence = 2L + position, entityType = module.Statue, x = tile.x, y = tile.y)) shouldBe
          List(Outcome.Accepted)
      }
      (module, simulation, Some(CoreAction.Slot(simulation.inspect(mapped)(_.occupant(TileCoordinate(x = 2, y = 10))), 0)))
    }

    val (module, simulation, slot) = prepared(Seq(TileCoordinate(x = 5, y = 10)))
    val blocked = submit(
      simulation,
      place(sequence = 5L, entityType = module.Altar, x = 4, y = 10, orientation = Some(Orientation.Rotated0), slot = slot)
    )
    submit(simulation, place(sequence = 6L, entityType = module.Altar, x = 4, y = 10, slot = slot)) shouldBe
      List(Outcome.Accepted)
    simulation.inspect(mapped)(view => view.placementOf(view.occupant(TileCoordinate(x = 4, y = 11))).orientation) shouldBe
      Orientation.Rotated90
    blocked should matchPattern { case List(Outcome.Rejected(Rejection.Engine.PlacementBlocked(_))) => }

    val (crowdedModule, crowded, crowdedSlot) = prepared(Seq(TileCoordinate(x = 5, y = 10), TileCoordinate(x = 4, y = 11)))
    submit(
      crowded,
      place(sequence = 5L, entityType = crowdedModule.Altar, x = 4, y = 10, slot = crowdedSlot)
    ) shouldBe blocked
  }

  it should "reject restored undo records with invalid values" in {
    val module = Sanctum()
    val simulation = create(module)
    submit(
      simulation,
      place(sequence = 1L, entityType = module.Forum, x = 2, y = 10),
      place(sequence = 2L, entityType = module.Statue, x = 10, y = 10),
      demolish(sequence = 3L, x = 10, y = 10, width = 1, height = 1)
    ) shouldBe
      List(Outcome.Accepted, Outcome.Accepted, Outcome.Accepted)
    simulation.step()
    val saved = simulation.snapshot()
    val pilgrims = saved.entityTypes.find(_.name == module.Pilgrim.name).toVector.flatMap(_.entities)
    def withRecords(edit: SimulationState.UndoRecord => SimulationState.UndoRecord): SimulationState =
      saved.copy(spaces = saved.spaces.map(space => space.copy(undo = space.undo.map(edit))))
    def withColumn(column: String, value: Int): SimulationState =
      withRecords { record =>
        record.copy(removed = record.removed.map { state =>
          state.copy(columns = state.columns.map {
            case ColumnState.IntValues(name, values) if name == column => ColumnState.IntValues(name, values.map(_ => value))
            case other                                                 => other
          })
        })
      }
    def rejects(state: SimulationState)(using Position): Assertion =
      an[IllegalArgumentException] should be thrownBy Simulation.restore(module = Sanctum(), state = state, settings = settings)

    Simulation.restore(module = Sanctum(), state = saved, settings = settings).snapshot() shouldBe saved
    saved.spaces.head.undo.map(record => (record.created.size, record.removed.map(_.name))) shouldBe
      Vector((1, Vector.empty), (1, Vector.empty), (0, Vector("sanctum.statue")))
    pilgrims.size shouldBe 2
    rejects(withRecords(_.copy(tick = saved.tick)))
    Simulation
      .restore(
        module = Sanctum(),
        state = withRecords(_.copy(tick = Tick(saved.tick.value - 1L))),
        settings = settings
      )
      .tick shouldBe saved.tick
    pilgrims.foreach(pilgrim => rejects(withRecords(record => record.copy(created = record.created :+ pilgrim))))
    rejects(withColumn(column = "owe.orientation", value = 8))
    rejects(withColumn(column = "owe.orientation", value = 1))
    rejects(withColumn(column = "owe.variant", value = 2))
    rejects(withColumn(column = "owe.origin", value = -1))
    rejects(withColumn(column = "owe.faction", value = -1))
  }

  it should "reject restored undo records that list entities placed in another space" in {
    val module = Sanctum()
    val other = unmapped
    val simulation = Simulation.create(
      module = module,
      seed = 11L,
      spaces = Seq(mapped, other),
      settings = settings,
      maps = SortedMap(mapped -> MapContent.flat(mapSize), other -> MapContent.flat(mapSize))
    )
    submit(
      simulation,
      place(sequence = 1L, entityType = module.Forum, x = 2, y = 10),
      place(sequence = 2L, entityType = module.Forum, x = 2, y = 10).copy(space = other)
    ) shouldBe
      List(Outcome.Accepted, Outcome.Accepted)
    simulation.step()
    val saved = simulation.snapshot()
    val elsewhere = simulation.inspect(other)(_.occupant(TileCoordinate(x = 2, y = 10)))
    val listed = saved.copy(spaces = saved.spaces.map { space =>
      if (space.space == mapped) space.copy(undo = space.undo.map(record => record.copy(created = record.created :+ elsewhere)))
      else space
    })

    Simulation.restore(module = Sanctum(), state = saved, settings = settings).snapshot() shouldBe saved
    an[IllegalArgumentException] should be thrownBy Simulation.restore(module = Sanctum(), state = listed, settings = settings)
  }

  it should "leave compound structures unchanged while probing and apply what probes predict" in {
    def scenario(
      policy: Placement.Demolition,
      probing: Boolean
    ): (SimulationState, SimulationCaches, List[(Outcome, Option[Outcome])]) = {
      val module = Sanctum(policy)
      val simulation = create(module)
      val (forum, _, _) = compound(simulation, module)
      simulation.step()
      val inputs = List(
        place(sequence = 4L, entityType = module.Temple, x = 10, y = 2),
        place(
          sequence = 5L,
          entityType = module.Statue,
          x = 2,
          y = 12,
          slot = Some(CoreAction.Slot(forum, 1))
        ),
        demolish(sequence = 6L, x = 2, y = 10, width = 2, height = 2),
        undo(7L, target = 6L),
        undo(8L, target = 4L)
      )
      val outcomes = inputs.map { input =>
        val predicted = Option.when(probing) {
          val before = (simulation.snapshot(), simulation.caches())
          val action = input.payload match {
            case Payload.Core(core) => core
            case other              => fail(s"Unexpected payload [$other]")
          }
          val result = simulation.probe(space = mapped, player = player, action = action)
          (simulation.snapshot(), simulation.caches()) shouldBe before
          result.outcome
        }
        val applied = submit(simulation, input.copy(tick = simulation.tick))
        simulation.step()
        (applied.head, predicted)
      }
      (simulation.snapshot(), simulation.caches(), outcomes)
    }

    Seq(Placement.Demolition.Cascade, Placement.Demolition.Forbid).foreach { policy =>
      val (state, caches, outcomes) = scenario(policy, probing = true)
      val (plainState, plainCaches, plainOutcomes) = scenario(policy, probing = false)

      outcomes.foreach((applied, predicted) => predicted shouldBe Some(applied))
      (state, caches, outcomes.map(_._1)) shouldBe (plainState, plainCaches, plainOutcomes.map(_._1))
    }
    scenario(Placement.Demolition.Forbid, probing = false)._3.map(_._1) should contain(
      Outcome.Rejected(Rejection.Engine.HasChildren)
    )
  }

  it should "produce the same compound structures for any number of partitions" in {
    def scenario(partitions: Int): (SimulationState, SimulationCaches) = {
      val module = Sanctum()
      val simulation = create(module, partitions = partitions)
      (0 until 12).foreach { tick =>
        def input(sequence: Long, action: CoreAction): InputAction =
          InputAction(
            tick = Tick(tick.toLong),
            player = player,
            sequence = sequence,
            space = mapped,
            payload = Payload.Core(action)
          )
        val x = (tick * 5) % 20
        val y = (tick * 7) % 18
        simulation.submit(
          Seq(
            input(
              1L,
              CoreAction.Place(entityType = module.Temple.name, origin = TileCoordinate(x = x, y = y), orientation = None)
            ),
            input(
              2L,
              CoreAction.Place(
                entityType = module.Forum.name,
                origin = TileCoordinate(x = (x + 9) % 20, y = (y + 4) % 18),
                orientation = None
              )
            )
          ) ++ Option.when(tick % 3 == 2)(
            input(
              3L,
              CoreAction.Demolish(TileRectangle(origin = TileCoordinate(x = y, y = x % 18), width = 4, height = 4))
            )
          )
        ): Unit
        module.growing = tick % 2 == 0
        simulation.step()
      }
      (simulation.snapshot(), simulation.caches())
    }
    val expected = scenario(partitions = 1)

    (2 to 4).foreach(partitions => scenario(partitions) shouldBe expected)
    expected._2.spaces.head.children should not be empty
  }

  private val player = PlayerId(1)
  private val mapped = SpaceId(0)
  private val unmapped = SpaceId(1)
  private val mapSize = MapSize(width = 24, height = 24)
  private val settings = SimulationSettings(partitions = 1, wheelSize = 8, initialCapacity = 4)

  private def create(module: Sanctum, structures: Vector[MapContent.Structure] = Vector.empty, partitions: Int = 1): Simulation =
    Simulation.create(
      module = module,
      seed = 11L,
      spaces = Seq(mapped, unmapped),
      settings = settings.copy(partitions = partitions),
      maps = SortedMap(mapped -> MapContent.flat(mapSize).copy(structures = structures))
    )

  private def place(
    sequence: Long,
    entityType: EntityType,
    x: Int,
    y: Int,
    orientation: Option[Orientation] = None,
    slot: Option[CoreAction.Slot] = None
  ): InputAction =
    InputAction(
      tick = Tick(0L),
      player = player,
      sequence = sequence,
      space = mapped,
      payload = Payload.Core(
        CoreAction.Place(
          entityType = entityType.name,
          origin = TileCoordinate(x = x, y = y),
          orientation = orientation,
          slot = slot
        )
      )
    )

  private def demolish(sequence: Long, x: Int, y: Int, width: Int, height: Int): InputAction =
    InputAction(
      tick = Tick(0L),
      player = player,
      sequence = sequence,
      space = mapped,
      payload = Payload.Core(
        CoreAction.Demolish(TileRectangle(origin = TileCoordinate(x = x, y = y), width = width, height = height))
      )
    )

  private def undo(sequence: Long, target: Long): InputAction =
    InputAction(
      tick = Tick(0L),
      player = player,
      sequence = sequence,
      space = mapped,
      payload = Payload.Core(CoreAction.Undo(target))
    )

  private def submit(simulation: Simulation, inputs: InputAction*): List[Outcome] =
    simulation.submit(inputs).map(_.outcome).toList

  private def compound(simulation: Simulation, module: Sanctum): (EntityId, EntityId, EntityId) = {
    submit(simulation, place(sequence = 1L, entityType = module.Forum, x = 2, y = 10)): Unit
    val forum = simulation.inspect(mapped)(_.occupant(TileCoordinate(x = 2, y = 10)))
    submit(
      simulation,
      place(
        sequence = 2L,
        entityType = module.Altar,
        x = 4,
        y = 10,
        slot = Some(CoreAction.Slot(forum, 0))
      )
    ): Unit
    val altar = simulation.inspect(mapped)(_.occupant(TileCoordinate(x = 4, y = 10)))
    submit(
      simulation,
      place(
        sequence = 3L,
        entityType = module.Candle,
        x = 4,
        y = 11,
        slot = Some(CoreAction.Slot(altar, 0))
      )
    ): Unit
    val candle = simulation.inspect(mapped)(_.occupant(TileCoordinate(x = 4, y = 11)))
    module.trace.clear()
    (forum, altar, candle)
  }

  private def steppedConsistently(simulation: Simulation): Assertion = {
    simulation.step()
    Simulation.restore(module = Sanctum(), state = simulation.snapshot(), settings = settings).caches() shouldBe
      simulation.caches()
  }
}

object SimulationCompoundSpec {
  final class Sanctum(policy: Placement.Demolition = Placement.Demolition.Cascade) extends GameModule {
    val trace: mutable.ListBuffer[String] = mutable.ListBuffer.empty
    val requests: mutable.TreeMap[Long, EntityContext.Update => Unit] = mutable.TreeMap.empty
    var growing: Boolean = false

    abstract class Piece(typeName: String, typePlacement: Placement)
        extends EntityType(name = typeName, phase = Phase.Buildings, placement = Some(typePlacement)) {
      override def update(context: EntityContext.Update): WakeRequest = WakeRequest.Never
    }

    abstract class Requested(typeName: String, typePlacement: Placement) extends Piece(typeName, typePlacement) {
      override def update(context: EntityContext.Update): WakeRequest = {
        requests.remove(context.self.value).foreach(_(context))
        WakeRequest.at(Tick(context.tick.value + 1L))
      }
    }

    object Temple
        extends Piece(
          "sanctum.temple",
          Placement(
            variants = Vector(
              Placement.Variant(
                Footprint.rectangle(width = 3, height = 2),
                slots = Vector(
                  Placement.Slot(TileOffset(0, 2), Vector("sanctum.statue")),
                  Placement.Slot(TileOffset(1, 2), Vector("sanctum.altar", "sanctum.statue"))
                )
              )
            ),
            orientations = Vector(Orientation.Rotated0, Orientation.Rotated90),
            assembly = Placement.Assembly.Atomic
          )
        )

    object Forum
        extends Requested(
          "sanctum.forum",
          Placement(
            Vector(
              Placement.Variant(
                Footprint.rectangle(width = 2, height = 2),
                slots = Vector(
                  Placement.Slot(TileOffset(2, 0), Vector("sanctum.altar")),
                  Placement.Slot(TileOffset(0, 2), Vector("sanctum.statue", "sanctum.altar"))
                )
              ),
              Placement.Variant(
                Footprint.rectangle(width = 2, height = 2),
                slots = Vector(Placement.Slot(TileOffset(2, 0), Vector("sanctum.altar")))
              ),
              Placement.Variant(
                Footprint.rectangle(width = 2, height = 4),
                slots = Vector(Placement.Slot(TileOffset(2, 0), Vector("sanctum.altar")))
              ),
              Placement.Variant(Footprint.rectangle(width = 2, height = 2)),
              Placement.Variant(
                Footprint.rectangle(width = 2, height = 2),
                slots = Vector(Placement.Slot(TileOffset(2, 1), Vector("sanctum.altar")))
              ),
              Placement.Variant(
                Footprint.rectangle(width = 2, height = 2),
                slots = Vector(Placement.Slot(TileOffset(2, 0), Vector("sanctum.statue")))
              )
            ),
            demolition = policy
          )
        )

    object Tower
        extends Requested(
          "sanctum.tower",
          Placement(
            Vector(
              Placement.Variant(
                Footprint.rectangle(width = 1, height = 1),
                slots = Vector(Placement.Slot(TileOffset(1, 0), Vector("sanctum.tower")))
              ),
              Placement.Variant(Footprint.rectangle(width = 2, height = 1))
            )
          )
        )

    object Altar
        extends Piece(
          "sanctum.altar",
          Placement(
            Vector(
              Placement.Variant(
                Footprint.rectangle(width = 2, height = 1),
                slots = Vector(Placement.Slot(TileOffset(0, 1), Vector("sanctum.candle")))
              )
            ),
            orientations = Vector(Orientation.Rotated0, Orientation.Rotated90)
          )
        )

    object Statue
        extends EntityType(
          name = "sanctum.statue",
          phase = Phase.Buildings,
          placement = Some(
            Placement(
              Vector(
                Placement.Variant(Footprint.rectangle(width = 1, height = 1)),
                Placement.Variant(Footprint.rectangle(width = 1, height = 2))
              )
            )
          )
        ) {
      override def update(context: EntityContext.Update): WakeRequest = {
        if (growing && context.placementOf(context.self).variant == 0) context.grow(1)
        WakeRequest.at(Tick(context.tick.value + 1L))
      }
    }

    object Candle
        extends Piece("sanctum.candle", Placement(Vector(Placement.Variant(Footprint.rectangle(width = 1, height = 1)))))

    object Obelisk
        extends Piece(
          "sanctum.obelisk",
          Placement(
            Vector(
              Placement.Variant(
                Footprint.rectangle(width = 1, height = 1),
                slots = Vector(Placement.Slot(TileOffset(0, 0), Vector("sanctum.statue")))
              )
            ),
            assembly = Placement.Assembly.Atomic
          )
        )

    object Gate
        extends Piece(
          "sanctum.gate",
          Placement(
            Vector(
              Placement.Variant(
                Footprint.rectangle(width = 1, height = 1),
                slots = Vector(Placement.Slot(TileOffset(1, 1), Vector("sanctum.statue")))
              )
            ),
            assembly = Placement.Assembly.Atomic
          )
        )

    object Pilgrim extends EntityType("sanctum.pilgrim", Phase.Walkers) {
      override def update(context: EntityContext.Update): WakeRequest = WakeRequest.Never
    }

    object Recorder extends PlacementHandler {
      override def validate(view: SystemView, plan: PlacementPlan): PlacementHandler.Verdict = {
        trace += s"plan ${plan.entityType.name} ${plan.placements.size}"
        PlacementHandler.Verdict.Approved(plan.placements.size.toLong)
      }

      override def initialize(context: SpawnContext, candidate: Candidate): Unit = {
        val attachment = candidate.attachment.map(found => (found.parent.value, found.slot))
        trace += s"init ${candidate.entityType.name} $attachment"
      }

      override def apply(context: SystemView.Commit, plan: PlacementPlan, price: Long, placed: Vector[EntityId]): Unit =
        trace += s"placed ${placed.size}"

      override def validate(view: SystemView, plan: DemolitionPlan): PlacementHandler.Verdict = {
        trace += s"demolish ${plan.entities.size}"
        PlacementHandler.Verdict.Approved(price = 0L)
      }

      override def apply(context: SystemView.Commit, plan: DemolitionPlan, price: Long): Unit = ()

      override def validate(view: SystemView, plan: UndoPlan): PlacementHandler.Verdict =
        PlacementHandler.Verdict.Approved(price = 0L)

      override def apply(context: SystemView.Commit, plan: UndoPlan, price: Long, restored: Vector[EntityId]): Unit = ()
    }

    override val id: ModuleId = ModuleId("sanctum")
    override val apiVersion: Int = EngineApi.Version
    override val schemaVersion: Int = 1
    override val behaviorVersion: Int = 1
    override val entityTypes: Seq[EntityType] = Seq(Temple, Forum, Statue, Altar, Candle, Obelisk, Pilgrim, Gate, Tower)
    override val tileLayers: Seq[TileLayer] = Seq.empty
    override val areaEffects: Seq[AreaEffect] = Seq.empty
    override val movementLayers: Seq[MovementLayer] = Seq.empty
    override val costProfiles: Seq[CostProfile] = Seq.empty
    override val transitions: Seq[Transition] = Seq.empty
    override val pathingSettings: PathingSettings = PathingSettings.Disabled
    override val placementConditions: Seq[PlacementCondition] = Seq.empty
    override val placementHandler: PlacementHandler = Recorder
    override val undoSettings: UndoSettings = UndoSettings(window = 5L, depth = 5)
    override val systems: Seq[SimulationSystem[?]] = Seq.empty
    override val eventHandlers: Seq[EventHandler] = Seq.empty
    override val actionHandlers: Seq[ActionHandler] = Seq.empty
    override val randomPurposes: Seq[RandomPurpose] = Seq.empty
    override val migrations: Seq[ModuleMigration] = Seq.empty

    override def initialize(context: SystemView.Setup): Unit =
      context.spawn(Pilgrim, WakeRequest.Never)(_ => ()): Unit
  }
}
