package io.github.sndnv.owe.lint

import scala.quoted.Quotes

object Randomness extends DeterminismWart {
  override def message: String =
    "unseeded randomness is not allowed in simulation code; use the engine's counter-based RNG"

  override protected def forbiddenTypes(using q: Quotes): List[q.reflect.TypeRepr] = {
    import q.reflect.*
    List(TypeRepr.of[scala.util.Random], TypeRepr.of[java.util.random.RandomGenerator])
  }

  override protected def allowedTypes(using q: Quotes): List[q.reflect.TypeRepr] = Nil

  override protected def forbiddenName(name: String): Boolean =
    forbiddenNames.contains(name) || forbiddenPrefixes.exists(name.startsWith)

  private val forbiddenNames: Set[String] = Set(
    "java.lang.Math.random",
    "java.lang.StrictMath.random",
    "java.util.UUID.randomUUID",
    "java.util.Collections.shuffle",
    "scala.math.package.random"
  )

  private val forbiddenPrefixes: Seq[String] = Seq(
    "java.util.random."
  )
}
