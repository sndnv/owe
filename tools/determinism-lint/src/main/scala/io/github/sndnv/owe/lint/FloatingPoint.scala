package io.github.sndnv.owe.lint

import scala.quoted.Quotes

object FloatingPoint extends DeterminismWart {
  override def message: String =
    "floating point is not allowed in simulation code; use the engine's fixed-point types"

  override protected def forbiddenTypes(using q: Quotes): List[q.reflect.TypeRepr] = {
    import q.reflect.*
    List(TypeRepr.of[Float], TypeRepr.of[Double], TypeRepr.of[java.lang.Float], TypeRepr.of[java.lang.Double])
  }

  override protected def allowedTypes(using q: Quotes): List[q.reflect.TypeRepr] = Nil

  override protected def forbiddenName(name: String): Boolean = false
}
