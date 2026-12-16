package io.github.sndnv.owe.game.testbed.transit

import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.entity.EntityContext
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.entity.EntityType
import io.github.sndnv.owe.api.entity.Message
import io.github.sndnv.owe.api.entity.Phase
import io.github.sndnv.owe.api.entity.SpawnContext
import io.github.sndnv.owe.api.entity.WakeRequest
import io.github.sndnv.owe.api.entity.column.Column
import io.github.sndnv.owe.api.entity.column.ColumnWriter
import io.github.sndnv.owe.api.map.Footprint
import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.api.map.TileOffset
import io.github.sndnv.owe.api.movement.Goal
import io.github.sndnv.owe.api.movement.Hub
import io.github.sndnv.owe.api.movement.MovementStatus
import io.github.sndnv.owe.api.placement.Placement

final class TransitTypes(parameters: TransitParameters) {
  abstract class Structure(typeName: String, surfaces: Vector[Placement.Surface], passages: Vector[Placement.Passage])
      extends EntityType(
        name = typeName,
        phase = Phase.Terrain,
        placement = Some(
          Placement(
            variants = Vector(Placement.Variant(footprint = Footprint.rectangle(width = 1, height = 1), passages = passages)),
            surfaces = surfaces
          )
        )
      ) {
    override def update(context: EntityContext.Update): WakeRequest = WakeRequest.Never
  }

  abstract class Building(typeName: String, size: Int)
      extends EntityType(
        name = typeName,
        phase = Phase.Buildings,
        placement = Some(
          Placement(
            variants = Vector(Placement.Variant(Footprint.rectangle(width = size, height = size))),
            attachment = Some(parameters.attachment)
          )
        )
      ) {
    protected final def dispatch(context: EntityContext.Update, walker: Walker)(
      initializer: (SpawnContext, TileCoordinate) => Unit
    ): Unit =
      context.attachmentsOf(context.self).headOption.foreach { tile =>
        context.spawn(walker, WakeRequest.at(Tick(context.tick.value + 1L))) { spawned =>
          spawned.locate(layer = TransitLayers.Street.name, tile = tile)
          initializer(spawned, tile)
        }
      }
  }

  abstract class Walker(typeName: String, walker: TransitParameters.Walker)
      extends EntityType(name = typeName, phase = Phase.Walkers, movement = Some(walker.movement)) {
    protected val priority: Int = walker.priority

    protected def start(context: EntityContext.Update): Unit

    protected def arrive(context: EntityContext.Update): Unit

    protected def walk(context: EntityContext.Update): Unit = ()

    protected def stop(context: EntityContext.Update): Unit =
      finish(context, TransitEvents.Count.Stranded)

    final override def update(context: EntityContext.Update): WakeRequest = {
      context.statusOf(context.self) match {
        case MovementStatus.Idle                             => start(context)
        case MovementStatus.Arrived                          => arrive(context)
        case status if TransitTypes.Stopped.contains(status) => stop(context)
        case _                                               => walk(context)
      }
      WakeRequest.Never
    }

    protected final def finish(context: EntityContext.Update, count: TransitEvents.Count): Unit = {
      context.emit(TransitEvents.Counted(count))
      context.despawn()
    }
  }

  object Road
      extends Structure(
        typeName = "testbed-transit.road",
        surfaces = Vector(street("road"), land("meadow")),
        passages = Vector.empty
      )

  object Ramp
      extends Structure(
        typeName = "testbed-transit.ramp",
        surfaces = Vector(street("ramp"), land("meadow")),
        passages = Vector.empty
      )

  object Gatehouse
      extends Structure(typeName = "testbed-transit.gatehouse", surfaces = Vector(street("gatehouse")), passages = Vector.empty)

  object Garden
      extends Structure(
        typeName = "testbed-transit.garden",
        surfaces = Vector(street("garden"), land("meadow")),
        passages = Vector.empty
      )

  object Wall
      extends Structure(
        typeName = "testbed-transit.wall",
        surfaces = Vector(Placement.Surface(TransitLayers.Wall.name, "wall")),
        passages = Vector.empty
      )

  object Stairs
      extends Structure(
        typeName = "testbed-transit.stairs",
        surfaces = Vector(street("road"), Placement.Surface(TransitLayers.Wall.name, "wall")),
        passages = Vector(Placement.Passage(TransitLayers.StairsTransition, TileOffset(0, 0)))
      )

  object Dock
      extends Structure(
        typeName = "testbed-transit.dock",
        surfaces = Vector(street("road"), Placement.Surface(TransitLayers.Lake.name, "water")),
        passages = Vector(Placement.Passage(TransitLayers.DockTransition, TileOffset(0, 0)))
      )

  object Monument
      extends Structure(typeName = "testbed-transit.monument", surfaces = Vector(land("meadow")), passages = Vector.empty)

  object Home extends Building(typeName = "testbed-transit.home", size = 1) {
    override def update(context: EntityContext.Update): WakeRequest = {
      dispatch(context, Buyer)((spawned, tile) => spawned.set(Buyer.origin, tile.value))
      WakeRequest.at(Tick(context.tick.value + parameters.homeInterval))
    }
  }

  object Storage extends Building(typeName = "testbed-transit.storage", size = 2) {
    val visits: Column.OfInt = intColumn("visits")
    val deliveries: Column.OfInt = intColumn("deliveries")

    override def update(context: EntityContext.Update): WakeRequest = {
      context.declareHub(
        layer = TransitLayers.Street.name,
        profile = parameters.buyer.movement.profile,
        direction = Hub.Direction.To
      )
      WakeRequest.Never
    }

    override def receive(context: EntityContext.Receive, source: EntityId, message: Message): Unit =
      message match {
        case TransitMessages.Visit    => context.set(visits, context.get(visits) + 1)
        case TransitMessages.Delivery => context.set(deliveries, context.get(deliveries) + 1)
      }
  }

  object Workshop extends Building(typeName = "testbed-transit.workshop", size = 2) {
    val sent: Column.OfInt = intColumn("sent")

    override def update(context: EntityContext.Update): WakeRequest = {
      val number = context.get(sent)
      dispatch(context, Cart)((spawned, _) => spawned.set(Cart.number, number))
      context.set(sent, number + 1)
      WakeRequest.at(Tick(context.tick.value + parameters.workshopInterval))
    }
  }

  object Temple extends Building(typeName = "testbed-transit.temple", size = 2) {
    override def update(context: EntityContext.Update): WakeRequest = {
      val temple = context.self
      dispatch(context, Priest)((spawned, _) => spawned.set(Priest.home, temple))
      WakeRequest.at(Tick(context.tick.value + parameters.templeInterval))
    }
  }

  object Priest extends Walker(typeName = "testbed-transit.priest", walker = parameters.priest) {
    val home: Column.OfEntityId = entityColumn("home")

    override protected def start(context: EntityContext.Update): Unit = {
      val temple = context.get(home)
      if (context.isAlive(temple)) context.roam(roaming = parameters.roaming, home = temple, priority = priority)
      else finish(context, TransitEvents.Count.Stranded)
    }

    override protected def arrive(context: EntityContext.Update): Unit =
      finish(context, TransitEvents.Count.Served)

    override protected def walk(context: EntityContext.Update): Unit =
      context.stamp(layer = TransitLayers.served, range = parameters.serviceRange, value = context.tick)
  }

  object Buyer extends Walker(typeName = "testbed-transit.buyer", walker = parameters.buyer) {
    val origin: Column.OfInt = intColumn("origin")
    val returning: Column.OfBoolean = booleanColumn("returning")

    override protected def start(context: EntityContext.Update): Unit = {
      val storages = storagesNear(context)
      if (storages.isEmpty) finish(context, TransitEvents.Count.Stranded)
      else
        context.route(
          goal = Goal.BestOf(candidates = storages, maxCost = parameters.buyerMaxCost),
          priority = priority,
          shared = false
        )
    }

    override protected def arrive(context: EntityContext.Update): Unit =
      if (context.get(returning)) finish(context, TransitEvents.Count.Returned)
      else {
        context.send(context.targetOf(context.self), TransitMessages.Visit)
        context.emit(TransitEvents.Counted(TransitEvents.Count.Bought))
        context.set(returning, true)
        context.route(
          goal = Goal.ToTile(layer = TransitLayers.Street.name, tile = TileCoordinate.fromValue(context.get(origin))),
          priority = priority,
          shared = false
        )
      }
  }

  object Cart extends Walker(typeName = "testbed-transit.cart", walker = parameters.cart) {
    val number: Column.OfInt = intColumn("number")

    override protected def start(context: EntityContext.Update): Unit = {
      val storages = storagesNear(context)
      if (storages.isEmpty) finish(context, TransitEvents.Count.Stranded)
      else
        context.route(
          goal = Goal.ToEntity(storages(context.get(number) % storages.size)),
          priority = priority,
          shared = false
        )
    }

    override protected def arrive(context: EntityContext.Update): Unit = {
      context.send(context.targetOf(context.self), TransitMessages.Delivery)
      finish(context, TransitEvents.Count.Delivered)
    }
  }

  object Guard extends Walker(typeName = "testbed-transit.guard", walker = parameters.guard) {
    val home: Column.OfInt = intColumn("home")
    val post: Column.OfInt = intColumn("post")
    val retreating: Column.OfBoolean = booleanColumn("retreating")

    override protected def start(context: EntityContext.Update): Unit =
      context.route(
        goal = Goal.ToTile(layer = TransitLayers.Wall.name, tile = TileCoordinate.fromValue(context.get(post))),
        priority = priority,
        shared = false
      )

    override protected def arrive(context: EntityContext.Update): Unit =
      finish(context, if (context.get(retreating)) TransitEvents.Count.Retreated else TransitEvents.Count.Patrolled)

    override protected def stop(context: EntityContext.Update): Unit =
      if (context.statusOf(context.self) == MovementStatus.Blocked && !context.get(retreating)) {
        context.set(retreating, true)
        context.route(
          goal = Goal.ToTile(layer = TransitLayers.Street.name, tile = TileCoordinate.fromValue(context.get(home))),
          priority = priority,
          shared = false
        )
      } else super.stop(context)
  }

  object Reveler extends Walker(typeName = "testbed-transit.reveler", walker = parameters.reveler) {
    val target: Column.OfInt = intColumn("target")

    override protected def start(context: EntityContext.Update): Unit =
      context.route(
        goal = Goal.ToTile(layer = TransitLayers.Land.name, tile = TileCoordinate.fromValue(context.get(target))),
        priority = priority,
        shared = true
      )

    override protected def arrive(context: EntityContext.Update): Unit =
      finish(context, TransitEvents.Count.Gathered)
  }

  object Ledger extends EntityType(name = "testbed-transit.ledger", phase = Phase.Terrain) {
    val counts: Vector[Column.OfInt] =
      TransitEvents.Count.values.toVector.map(count => intColumn(count.column, ColumnWriter.Systems))
    val covered: Column.OfInt = intColumn("covered", ColumnWriter.Systems)

    override def update(context: EntityContext.Update): WakeRequest = WakeRequest.Never
  }

  val all: Seq[EntityType] =
    Seq(
      Road,
      Ramp,
      Gatehouse,
      Garden,
      Wall,
      Stairs,
      Dock,
      Monument,
      Home,
      Storage,
      Workshop,
      Temple,
      Priest,
      Buyer,
      Cart,
      Guard,
      Reveler,
      Ledger
    )

  private def street(movementClass: String): Placement.Surface =
    Placement.Surface(TransitLayers.Street.name, movementClass)

  private def land(movementClass: String): Placement.Surface =
    Placement.Surface(TransitLayers.Land.name, movementClass)

  private def storagesNear(context: EntityContext): Vector[EntityId] = {
    val found = Vector.newBuilder[EntityId]
    val tile = context.locationOf(context.self).tile
    context.mapSize.foreach { size =>
      context.foreach(Storage, TransitArea.around(size = size, tile = tile, reach = parameters.storageReach))(found += _)
    }
    found.result()
  }
}

object TransitTypes {
  val Stopped: Vector[MovementStatus] =
    Vector(MovementStatus.Failed, MovementStatus.GoalLost, MovementStatus.RoadLost, MovementStatus.Blocked)
}
