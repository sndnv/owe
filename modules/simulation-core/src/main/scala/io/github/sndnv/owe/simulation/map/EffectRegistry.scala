package io.github.sndnv.owe.simulation.map

import io.github.sndnv.owe.api.effect.AreaEffect
import io.github.sndnv.owe.simulation.store.EntityTypeRegistry

import scala.collection.immutable.SortedMap

final class EffectRegistry(areaEffects: Seq[AreaEffect], registry: EntityTypeRegistry) {
  val effects: Vector[AreaEffect] = areaEffects.toVector

  private val names = effects.map(_.name)

  require(
    names.diff(names.distinct).isEmpty,
    s"Duplicate area effect names found: [${names.diff(names.distinct).mkString(", ")}]"
  )

  private val positions: SortedMap[String, Int] = SortedMap.from(names.zipWithIndex)

  val contributions: Vector[Vector[(Int, Vector[Int])]] =
    registry.types.map { entityType =>
      entityType.placement.toVector.flatMap(_.effects).map { contribution =>
        require(
          positions.contains(contribution.effect),
          s"Entity type [${entityType.name}] contributes to an unknown area effect [${contribution.effect}]"
        )
        (positions(contribution.effect), contribution.parameters)
      }
    }

  def indexOf(effect: AreaEffect): Int = {
    val index = effects.indexWhere(_ eq effect)
    require(index >= 0, s"Area effect [${effect.name}] is not registered")
    index
  }
}
