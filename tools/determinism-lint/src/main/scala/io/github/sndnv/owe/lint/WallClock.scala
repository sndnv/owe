package io.github.sndnv.owe.lint

import scala.quoted.Quotes

object WallClock extends DeterminismWart {
  override def message: String =
    "wall-clock time is not allowed in simulation code; use the simulation tick"

  override protected def forbiddenTypes(using q: Quotes): List[q.reflect.TypeRepr] = {
    import q.reflect.*
    List(TypeRepr.of[java.time.InstantSource], TypeRepr.of[java.util.Date], TypeRepr.of[java.util.Calendar])
  }

  override protected def allowedTypes(using q: Quotes): List[q.reflect.TypeRepr] = Nil

  override protected def forbiddenName(name: String): Boolean =
    forbiddenNames.contains(name) ||
      (name.startsWith("java.time.") && (name.endsWith(".now") || name.endsWith(".dateNow")))

  private val forbiddenNames: Set[String] = Set(
    "java.lang.System.currentTimeMillis",
    "java.lang.System.nanoTime"
  )
}
