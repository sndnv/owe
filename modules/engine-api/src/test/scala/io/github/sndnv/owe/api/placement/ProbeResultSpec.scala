package io.github.sndnv.owe.api.placement

import io.github.sndnv.owe.api.core.FactionId
import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.entity.EntityTypeSpec
import io.github.sndnv.owe.api.input.Outcome
import io.github.sndnv.owe.api.input.PlayerId
import io.github.sndnv.owe.api.input.Rejection
import io.github.sndnv.owe.api.map.Orientation
import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.api.map.TileRectangle
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.immutable.SortedMap

class ProbeResultSpec extends AnyFlatSpec with Matchers {
  private val origin = TileCoordinate(x = 2, y = 3)
  private val blocked = TileCoordinate(x = 4, y = 3)
  private val candidate = Candidate(
    entityType = EntityTypeSpec.PlaceableType,
    origin = origin,
    orientation = Orientation.Rotated0,
    variant = 0,
    faction = FactionId.Empty
  )
  private val plan = PlacementPlan(
    player = PlayerId(1),
    entityType = EntityTypeSpec.PlaceableType,
    placements = Vector(candidate),
    skipped = Vector.empty
  )

  "A ProbeResult" should "provide the outcome of applying complete placements" in {
    ProbeResult.Placing(plan = plan, price = 5L, reasons = SortedMap.empty).outcome shouldBe Outcome.Accepted
  }

  it should "provide the outcome of applying partial placements" in {
    ProbeResult
      .Placing(plan = plan.copy(skipped = Vector(blocked)), price = 5L, reasons = SortedMap(blocked -> "free"))
      .outcome shouldBe Outcome.Partial(Vector(blocked))
  }

  it should "provide the outcome of applying demolitions" in {
    val demolition = DemolitionPlan(
      player = PlayerId(1),
      area = TileRectangle(origin = origin, width = 2, height = 2),
      entities = Vector(EntityId(index = 1, generation = 0))
    )

    ProbeResult.Demolishing(demolition, price = 2L).outcome shouldBe Outcome.Accepted
  }

  it should "provide the outcome of applying undos" in {
    val undo = UndoPlan(
      player = PlayerId(1),
      sequence = 3L,
      tick = Tick(4L),
      price = 5L,
      removing = Vector(EntityId(index = 1, generation = 0)),
      restoring = Vector.empty
    )

    ProbeResult.Undoing(undo, price = -5L).outcome shouldBe Outcome.Accepted
  }

  it should "provide the outcome of applying rejected actions" in {
    ProbeResult.Rejected(Rejection.Engine.NothingToPlace).outcome shouldBe Outcome.Rejected(Rejection.Engine.NothingToPlace)
  }
}
