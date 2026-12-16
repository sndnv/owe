package io.github.sndnv.owe.game.testbed.transit

import io.github.sndnv.owe.api.core.Tick
import io.github.sndnv.owe.api.entity.EntityId
import io.github.sndnv.owe.api.entity.WakeRequest
import io.github.sndnv.owe.api.event.Event
import io.github.sndnv.owe.api.event.EventHandler
import io.github.sndnv.owe.api.map.Distance
import io.github.sndnv.owe.api.map.TileCoordinate
import io.github.sndnv.owe.api.system.SimulationSystem
import io.github.sndnv.owe.api.system.SystemStage
import io.github.sndnv.owe.api.system.SystemView

import scala.collection.immutable.SortedMap

final class TransitSystems(types: TransitTypes, parameters: TransitParameters) {
  import types.Guard
  import types.Home
  import types.Ledger
  import types.Monument
  import types.Reveler
  import types.Stairs

  object Watch
      extends SimulationSystem[Vector[(TileCoordinate, TileCoordinate)]](
        name = "testbed-transit.watch",
        stage = SystemStage.AfterWalkers,
        cadence = parameters.watchCadence,
        offset = 0L
      ) {
    override def compute(context: SystemView.Compute): Vector[(TileCoordinate, TileCoordinate)] = {
      val found = Vector.newBuilder[TileCoordinate]
      context.foreach(Stairs)(stairs => found += context.placementOf(stairs).origin)
      val posts = found.result()
      val partners = partnersOf(context, posts)
      val forward = context.tick.value / (parameters.watchCadence * parameters.watchShift) % 2L == 0L
      posts.indices.toVector.flatMap { index =>
        partners(index).filter(partner => partner > index && partners(partner).contains(index)).map { partner =>
          if (forward) (posts(index), posts(partner)) else (posts(partner), posts(index))
        }
      }
    }

    override def commit(context: SystemView.Commit, result: Vector[(TileCoordinate, TileCoordinate)]): Unit =
      result.foreach { (home, post) =>
        (0 until parameters.watchSize).foreach { _ =>
          context.spawn(Guard, WakeRequest.at(Tick(context.tick.value + 1L))) { spawned =>
            spawned.locate(layer = TransitLayers.Street.name, tile = home)
            spawned.set(Guard.home, home.value)
            spawned.set(Guard.post, post.value)
          }: Unit
        }
      }

    private def partnersOf(context: SystemView.Compute, posts: Vector[TileCoordinate]): Vector[Option[Int]] = {
      val indices = SortedMap.from(posts.zipWithIndex)
      posts.zipWithIndex.map { (post, index) =>
        val near = Vector.newBuilder[Int]
        context.mapSize.foreach { size =>
          context.foreach(Stairs, TransitArea.around(size = size, tile = post, reach = parameters.watchReach)) { stairs =>
            near ++= indices.get(context.placementOf(stairs).origin).filter(_ != index)
          }
        }
        near.result().minByOption(other => (Distance.Chebyshev.between(post, posts(other)), other))
      }
    }
  }

  object Festival
      extends SimulationSystem[Vector[(TileCoordinate, TileCoordinate)]](
        name = "testbed-transit.festival",
        stage = SystemStage.AfterWalkers,
        cadence = parameters.festivalCadence,
        offset = parameters.festivalOffset
      ) {
    override def compute(context: SystemView.Compute): Vector[(TileCoordinate, TileCoordinate)] = {
      val monuments = Vector.newBuilder[EntityId]
      context.foreach(Monument)(monuments += _)
      val random = context.random(TransitPurposes.Festival)
      val meadow = TransitLayers.Land.classValue("meadow")
      for {
        size <- context.mapSize.toVector
        target <- monuments.result().map(context.placementOf(_).origin)
        area = TransitArea.around(size = size, tile = target, reach = parameters.festivalRange)
        tile <- Vector.fill(parameters.festivalSize)(
          TileCoordinate(x = area.origin.x + random.nextInt(area.width), y = area.origin.y + random.nextInt(area.height))
        )
        if context.get(TransitLayers.ground, tile) == meadow && context.occupant(tile).isEmpty
      } yield (tile, target)
    }

    override def commit(context: SystemView.Commit, result: Vector[(TileCoordinate, TileCoordinate)]): Unit =
      result.foreach { (tile, target) =>
        context.spawn(Reveler, WakeRequest.at(Tick(context.tick.value + 1L))) { spawned =>
          spawned.locate(layer = TransitLayers.Land.name, tile = tile)
          spawned.set(Reveler.target, target.value)
        }: Unit
      }
  }

  object Census
      extends SimulationSystem[Int](
        name = "testbed-transit.census",
        stage = SystemStage.End,
        cadence = parameters.censusCadence,
        offset = 0L
      ) {
    override def compute(context: SystemView.Compute): Int = {
      var covered = 0
      context.foreach(Home) { home =>
        val served = context.get(TransitLayers.served, context.placementOf(home).origin).value
        if (served > 0L && context.tick.value - served <= parameters.serviceWindow) covered += 1
      }
      covered
    }

    override def commit(context: SystemView.Commit, result: Int): Unit =
      context.foreach(Ledger)(ledger => context.set(column = Ledger.covered, entity = ledger, value = result))
  }

  object Tally extends EventHandler {
    override val name: String = "testbed-transit.tally"

    override def handle(context: SystemView.Commit, event: Event): Unit =
      event match {
        case TransitEvents.Counted(count) =>
          val column = Ledger.counts(count.ordinal)
          context.foreach(Ledger)(ledger =>
            context.set(column = column, entity = ledger, value = context.get(column, ledger) + 1)
          )
      }
  }
}
