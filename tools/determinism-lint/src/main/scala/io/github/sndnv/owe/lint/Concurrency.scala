package io.github.sndnv.owe.lint

import scala.quoted.Quotes

object Concurrency extends DeterminismWart {
  override def message: String =
    "threads and concurrency are not allowed in simulation code"

  override protected def forbiddenTypes(using q: Quotes): List[q.reflect.TypeRepr] = Nil

  override protected def allowedTypes(using q: Quotes): List[q.reflect.TypeRepr] = Nil

  override protected def forbiddenName(name: String): Boolean =
    forbiddenNames.contains(name) || forbiddenPrefixes.exists(name.startsWith)

  private val forbiddenNames: Set[String] = Set(
    "java.lang.Object.synchronized",
    "java.util.Collection.parallelStream"
  )

  private val forbiddenPrefixes: Seq[String] = Seq(
    "scala.concurrent.",
    "scala.collection.concurrent.",
    "java.util.concurrent.",
    "java.lang.Thread",
    "java.lang.ref.Cleaner",
    "java.util.Timer",
    "java.util.Arrays.parallel"
  )
}
