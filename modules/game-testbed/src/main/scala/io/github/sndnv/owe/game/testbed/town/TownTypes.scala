package io.github.sndnv.owe.game.testbed.town

import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.decay.DecayingCounter
import io.github.sndnv.owe.api.effect.AreaEffect
import io.github.sndnv.owe.api.entity.EntityContext
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.entity.EntityType
import io.github.sndnv.owe.api.entity.Message
import io.github.sndnv.owe.api.entity.Phase
import io.github.sndnv.owe.api.entity.WakeRequest
import io.github.sndnv.owe.api.entity.column.Column
import io.github.sndnv.owe.api.entity.column.ColumnWriter
import io.github.sndnv.owe.api.input.Command
import io.github.sndnv.owe.api.map.Distance
import io.github.sndnv.owe.api.map.Footprint
import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.api.map.TileOffset
import io.github.sndnv.owe.api.map.TileRectangle
import io.github.sndnv.owe.api.placement.Placed
import io.github.sndnv.owe.api.placement.Placement

final class TownTypes(parameters: TownParameters) {
  val Appeal: AreaEffect =
    AreaEffect(
      name = "testbed-town.appeal",
      range = parameters.appealRange,
      distance = Distance.Chebyshev,
      falloff = (values, distance) => values(0) + values(1) * distance
    )

  abstract class Building(typeName: String, typePhase: Phase, typePlacement: Placement)
      extends EntityType(name = typeName, phase = typePhase, placement = Some(typePlacement)) {
    override def update(context: EntityContext.Update): WakeRequest = WakeRequest.Never
  }

  object Road
      extends Building(
        typeName = "testbed-town.road",
        typePhase = Phase.Terrain,
        typePlacement = Placement(Vector(square(1)), partial = parameters.roadPartial)
      )

  object Home
      extends EntityType(
        name = "testbed-town.home",
        phase = Phase.Buildings,
        placement = Some(
          Placement(
            variants = Vector(square(1), Placement.Variant(Footprint.rectangle(width = 2, height = 1)), square(2)),
            conditions = parameters.homeConditions,
            effects = parameters.homeEffects
          )
        )
      ) {
    val residents: Column.OfInt = intColumn("residents")
    val visits: Column.OfInt = intColumn("visits")
    val visited: Column.OfTick = tickColumn("visited")

    override def update(context: EntityContext.Update): WakeRequest = {
      val placed = context.placementOf(context.self)
      val visitors = DecayingCounter.value(
        level = context.get(visits),
        since = context.get(visited),
        now = context.tick,
        decay = parameters.visitDecay
      )
      val capacity = parameters.homeCapacity * placed.area.width * placed.area.height
      val current = context.get(residents)
      if (visitors > 0 && current < capacity) context.set(residents, current + 1)
      else if (visitors == 0 && current > 0) context.set(residents, current - 1)
      if (context.effect(Appeal, placed.origin) >= parameters.growThreshold) expand(context, placed)
      WakeRequest.at(Tick(context.tick.value + parameters.homeInterval))
    }

    override def receive(context: EntityContext.Receive, source: EntityId, message: Message): Unit =
      message match {
        case TownMessages.Visit =>
          val now = context.tick
          context.set(
            visits,
            DecayingCounter.add(
              level = context.get(visits),
              since = context.get(visited),
              now = now,
              decay = parameters.visitDecay,
              delta = 1,
              cap = parameters.visitCap
            )
          )
          context.set(visited, now)
        case Command(_) =>
          context.emit(TownEvents.Celebrated(context.self))
      }

    private def expand(context: EntityContext.Update, placed: Placed): Unit =
      placed.variant match {
        case 0 =>
          val x = placed.origin.x + 1
          val neighbours = Vector.newBuilder[EntityId]
          if (context.mapSize.exists(_.width > x))
            context.foreach(Home, TileRectangle(origin = TileCoordinate(x = x, y = placed.origin.y), width = 1, height = 1))(
              neighbours += _
            )
          neighbours.result().find(neighbour => context.placementOf(neighbour).variant == 0) match {
            case Some(neighbour) =>
              val own = context.get(residents)
              context.merge(Vector(neighbour), variant = 1) { (view, merged) =>
                merged.set(residents, own + view.get(residents, neighbour))
              }
            case None => context.grow(1)
          }
        case 1 => context.grow(2)
        case _ => ()
      }
  }

  object Farm
      extends EntityType(
        name = "testbed-town.farm",
        phase = Phase.Terrain,
        placement = Some(Placement(Vector(square(2)), conditions = parameters.farmConditions))
      ) {
    val harvests: Column.OfInt = intColumn("harvests")

    override def update(context: EntityContext.Update): WakeRequest = {
      context.set(harvests, context.get(harvests) + 1)
      WakeRequest.at(Tick(context.tick.value + parameters.harvestInterval))
    }
  }

  object Market
      extends Building(
        typeName = "testbed-town.market",
        typePhase = Phase.Buildings,
        typePlacement = Placement(
          Vector(square(2).copy(slots = Vector(Placement.Slot(TileOffset(2, 0), Vector("testbed-town.statue"))))),
          effects = parameters.marketEffects
        )
      )

  object Shrine
      extends Building(
        typeName = "testbed-town.shrine",
        typePhase = Phase.Buildings,
        typePlacement = Placement(
          variants = Vector(
            Placement.Variant(
              Footprint.rectangle(width = 3, height = 1),
              slots = Vector(
                Placement.Slot(TileOffset(0, 1), Vector("testbed-town.statue")),
                Placement.Slot(TileOffset(2, 1), Vector("testbed-town.statue"))
              )
            )
          ),
          assembly = Placement.Assembly.Atomic,
          demolition = parameters.shrineDemolition
        )
      )

  object Statue
      extends Building(
        typeName = "testbed-town.statue",
        typePhase = Phase.Buildings,
        typePlacement = Placement(Vector(square(1)), effects = parameters.statueEffects)
      )

  object Walker extends EntityType(name = "testbed-town.walker", phase = Phase.Walkers) {
    val target: Column.OfEntityId = entityColumn("target")
    val steps: Column.OfInt = intColumn("steps")

    override def update(context: EntityContext.Update): WakeRequest = {
      context.send(context.get(target), TownMessages.Visit)
      val left = context.get(steps) - 1
      context.set(steps, left)
      if (left <= 0 || context.random(TownPurposes.Wander).nextBoolean()) {
        context.emit(TownEvents.Returned(context.self))
        WakeRequest.Never
      } else WakeRequest.at(Tick(context.tick.value + parameters.walkerStep))
    }
  }

  object Ledger extends EntityType(name = "testbed-town.ledger", phase = Phase.Terrain) {
    val residents: Column.OfInt = intColumn("residents", ColumnWriter.Systems)
    val returned: Column.OfInt = intColumn("returned", ColumnWriter.Systems)
    val celebrations: Column.OfInt = intColumn("celebrations", ColumnWriter.Systems)

    override def update(context: EntityContext.Update): WakeRequest = WakeRequest.Never
  }

  val all: Seq[EntityType] = Seq(Road, Home, Farm, Market, Shrine, Statue, Walker, Ledger)

  private def square(size: Int): Placement.Variant =
    Placement.Variant(Footprint.rectangle(width = size, height = size))
}
