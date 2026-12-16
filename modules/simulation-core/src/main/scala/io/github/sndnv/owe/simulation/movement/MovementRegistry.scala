package io.github.sndnv.owe.simulation.movement

import io.github.sndnv.owe.api.map.Distance
import io.github.sndnv.owe.api.map.MapSize
import io.github.sndnv.owe.api.map.TileLayer
import io.github.sndnv.owe.api.movement.CostProfile
import io.github.sndnv.owe.api.movement.Movement
import io.github.sndnv.owe.api.movement.MovementLayer
import io.github.sndnv.owe.api.movement.Transition
import io.github.sndnv.owe.simulation.map.LayerRegistry
import io.github.sndnv.owe.simulation.store.EntityTypeRegistry

import java.math.BigInteger
import scala.collection.immutable.SortedMap

final class MovementRegistry(
  movementLayers: Seq[MovementLayer],
  costProfiles: Seq[CostProfile],
  moduleTransitions: Seq[Transition],
  tileLayers: LayerRegistry,
  registry: EntityTypeRegistry
) {
  val layers: Vector[MovementLayer] = movementLayers.toVector
  val profiles: Vector[CostProfile] = costProfiles.toVector
  val transitions: Vector[Transition] = moduleTransitions.toVector

  requireUnique(kind = "movement layer", names = layers.map(_.name))
  requireUnique(kind = "cost profile", names = profiles.map(_.name))
  requireUnique(kind = "transition", names = transitions.map(_.name))
  require(
    layers.size <= MovementRegistry.MaxLayers,
    s"Modules can declare at most [${MovementRegistry.MaxLayers}] movement layers but [${layers.size}] provided"
  )

  private val layerPositions: SortedMap[String, Int] = SortedMap.from(layers.map(_.name).zipWithIndex)
  private val transitionPositions: SortedMap[String, Int] = SortedMap.from(transitions.map(_.name).zipWithIndex)
  private val profilePositions: SortedMap[String, Int] = SortedMap.from(profiles.map(_.name).zipWithIndex)

  val terrains: Vector[(Int, TileLayer.OfInt)] =
    layers.zipWithIndex.flatMap { (layer, index) =>
      layer.terrain.map { terrain =>
        require(
          tileLayers.ints.exists(_ eq terrain),
          s"Movement layer [${layer.name}] takes classes from tile layer [${terrain.name}], which is not registered"
        )
        (index, terrain)
      }
    }

  val transitionLayers: Vector[(Int, Int)] =
    transitions.map { transition =>
      val user = s"Transition [${transition.name}]"
      (layerOf(name = transition.from, user = user), layerOf(name = transition.to, user = user))
    }

  profiles.foreach { profile =>
    val user = s"Cost profile [${profile.name}]"
    profile.layers.foreach { profileLayer =>
      val layer = layers(layerOf(name = profileLayer.layer, user = user))
      (profileLayer.weights.map(_.movementClass) ++ profileLayer.ramps).foreach { movementClass =>
        require(
          layer.classes.contains(movementClass),
          s"$user uses class [$movementClass], which movement layer [${layer.name}] does not have"
        )
      }
    }
    profile.transitions.foreach(transition => transitionOf(name = transition, user = user))
  }

  val costs: Vector[Vector[MovementRegistry.Costs]] =
    profiles.map { profile =>
      layers.map { layer =>
        val declared = profile.layers.find(_.layer == layer.name)
        MovementRegistry.Costs(
          weights = 0 +: layer.classes.map { movementClass =>
            declared.flatMap(_.weights.find(_.movementClass == movementClass)).fold(0)(_.weight)
          },
          ramps = false +: layer.classes.map(movementClass => declared.exists(_.ramps.contains(movementClass))),
          maxStep = profile.maxStep
        )
      }
    }

  val surfaces: Vector[Vector[Int]] =
    registry.types.map { entityType =>
      val declared = entityType.placement.toVector.flatMap(_.surfaces)
      val user = s"Entity type [${entityType.name}]"
      declared.foreach(surface => layerOf(name = surface.layer, user = user))
      layers.map { layer =>
        declared.find(_.layer == layer.name).fold(0) { surface =>
          require(
            layer.classes.contains(surface.movementClass),
            s"$user uses class [${surface.movementClass}], which movement layer [${layer.name}] does not have"
          )
          layer.classValue(surface.movementClass)
        }
      }
    }

  registry.types.foreach { entityType =>
    entityType.placement.toVector.flatMap(_.variants.flatMap(_.passages)).foreach { passage =>
      transitionOf(name = passage.transition, user = s"Entity type [${entityType.name}]")
    }
  }

  val networkLayers: Vector[Int] = layers.indices.toVector.filter(layers(_).kind == MovementLayer.Kind.Network)

  val gridLayers: Vector[Int] = layers.indices.toVector.filter(layers(_).kind == MovementLayer.Kind.Grid)

  val attachments: Vector[Option[MovementRegistry.Reach]] =
    registry.types.map { entityType =>
      entityType.placement.flatMap { placement =>
        placement.attachment.map { attachment =>
          val user = s"Entity type [${entityType.name}]"
          val layer = layerOf(name = attachment.layer, user = user)
          require(
            networkLayers.contains(layer),
            s"$user attaches to movement layer [${attachment.layer}], which is not a network layer"
          )
          val radius = attachment.metric match {
            case Distance.SquaredEuclidean => BigInteger.valueOf(attachment.distance.toLong).sqrt().intValueExact()
            case _                         => attachment.distance
          }
          val access = for {
            variant <- placement.variants.indices
            orientation <- placement.orientations
            shape = placement.oriented(variant, orientation)
            offset <- shape.access
          } yield shape.footprint.offsets.map(tile => Math.max(Math.abs(offset.dx - tile.dx), Math.abs(offset.dy - tile.dy))).min
          MovementRegistry.Reach(
            layer = layer,
            distance = attachment.distance,
            metric = attachment.metric,
            radius = radius,
            margin = radius + access.maxOption.getOrElse(0)
          )
        }
      }
    }

  val mobileProfiles: Vector[Option[Int]] =
    registry.types.map { entityType =>
      entityType.movement.map { declared =>
        require(
          profilePositions.contains(declared.profile),
          s"Entity type [${entityType.name}] moves with an unknown cost profile [${declared.profile}]"
        )
        profilePositions(declared.profile)
      }
    }

  val speeds: Vector[Int] = registry.types.map(_.movement.fold(0)(_.speed))

  val stepWakes: Vector[Boolean] = registry.types.map(_.movement.exists(_.stepWakes))

  val occupancies: Vector[Option[Movement.Occupancy]] = registry.types.map(_.movement.flatMap(_.occupancy))

  val listed: Vector[Vector[Boolean]] =
    profiles.map(profile => transitions.map(transition => profile.transitions.contains(transition.name)))

  val crossings: Vector[Vector[Vector[Int]]] =
    profiles.map { profile =>
      val listed = profile.transitions.map(transitionPositions)
      layers.indices.toVector.map { from =>
        layers.indices.toVector.map { to =>
          listed
            .filter(transition => transitionLayers(transition) == (from, to) || transitionLayers(transition) == (to, from))
            .map(transitions(_).cost)
            .minOption
            .getOrElse(-1)
        }
      }
    }

  val attachedTypes: Vector[Vector[Int]] =
    layers.indices.toVector.map(layer => attachments.indices.toVector.filter(attachments(_).exists(_.layer == layer)))

  def reachOf(typeIndex: Int): MovementRegistry.Reach =
    attachments(typeIndex).getOrElse(
      throw IllegalArgumentException(s"Entity type [${registry.types(typeIndex).name}] has no attachment")
    )

  def profileOf(typeIndex: Int): Int =
    mobileProfiles(typeIndex).getOrElse(
      throw IllegalArgumentException(s"Entity type [${registry.types(typeIndex).name}] does not move")
    )

  def layerIndex(name: String): Int =
    layerPositions.getOrElse(name, throw IllegalArgumentException(s"Unknown movement layer [$name]"))

  def profileIndex(name: String): Int =
    profilePositions.getOrElse(name, throw IllegalArgumentException(s"Unknown cost profile [$name]"))

  def transitionOf(name: String, user: String): Int = {
    require(transitionPositions.contains(name), s"$user uses an unknown transition [$name]")
    transitionPositions(name)
  }

  private def layerOf(name: String, user: String): Int = {
    require(layerPositions.contains(name), s"$user uses an unknown movement layer [$name]")
    layerPositions(name)
  }

  private def requireUnique(kind: String, names: Vector[String]): Unit =
    require(names.distinct.size == names.size, s"Duplicate [$kind] names found: [${names.diff(names.distinct).mkString(", ")}]")
}

object MovementRegistry {
  val MaxLayers: Int = Int.MaxValue / (MapSize.MaxDimension * MapSize.MaxDimension)

  final case class Reach(layer: Int, distance: Int, metric: Distance, radius: Int, margin: Int)

  final case class Costs(weights: Vector[Int], ramps: Vector[Boolean], maxStep: Int) {
    val lowest: Int = weights.filter(_ > 0).minOption.getOrElse(0)
  }
}
