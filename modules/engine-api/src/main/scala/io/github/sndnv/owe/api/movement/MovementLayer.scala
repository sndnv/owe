package io.github.sndnv.owe.api.movement

import io.github.sndnv.owe.api.map.TileLayer

import scala.collection.immutable.SortedMap

final case class MovementLayer(
  name: String,
  kind: MovementLayer.Kind,
  classes: Vector[String],
  terrain: Option[TileLayer.OfInt] = None
) {
  require(name.nonEmpty, "Movement layer names must not be empty")
  require(
    classes.nonEmpty && classes.size <= MovementLayer.MaxClasses,
    s"Movement layer [$name] must have between 1 and ${MovementLayer.MaxClasses} classes but [${classes.size}] provided"
  )
  require(
    classes.forall(_.nonEmpty) && classes.distinct.size == classes.size,
    s"Classes of movement layer [$name] must not be empty or repeated but [${classes.mkString(", ")}] provided"
  )
  require(
    terrain.isEmpty || kind == MovementLayer.Kind.Grid,
    s"Only grid layers take classes from terrain but network layer [$name] uses tile layer [${terrain.map(_.name).mkString}]"
  )

  private val values: SortedMap[String, Int] = SortedMap.from(classes.zip(1 to classes.size))

  def classValue(movementClass: String): Int =
    values.getOrElse(movementClass, throw IllegalArgumentException(s"Movement layer [$name] has no class [$movementClass]"))
}

object MovementLayer {
  val MaxClasses: Int = 31

  enum Kind {
    case Network, Grid
  }
}
