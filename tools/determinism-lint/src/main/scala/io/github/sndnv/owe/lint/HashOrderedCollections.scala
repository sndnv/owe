package io.github.sndnv.owe.lint

import scala.quoted.Quotes

object HashOrderedCollections extends DeterminismWart {
  override def message: String =
    "collections without a defined iteration order are not allowed in simulation code; use sorted or insertion-ordered collections"

  override protected def forbiddenTypes(using q: Quotes): List[q.reflect.TypeRepr] = {
    import q.reflect.*
    List(
      TypeRepr.of[scala.collection.Map[?, ?]],
      TypeRepr.of[scala.collection.Set[?]],
      TypeRepr.of[java.util.Map[?, ?]],
      TypeRepr.of[java.util.Set[?]]
    )
  }

  override protected def allowedTypes(using q: Quotes): List[q.reflect.TypeRepr] = {
    import q.reflect.*
    List(
      TypeRepr.of[scala.collection.SortedMap[?, ?]],
      TypeRepr.of[scala.collection.SortedSet[?]],
      TypeRepr.of[scala.collection.SeqMap[?, ?]],
      TypeRepr.of[scala.collection.immutable.ListSet[?]],
      TypeRepr.of[scala.collection.mutable.LinkedHashSet[?]],
      TypeRepr.of[java.util.SequencedMap[?, ?]],
      TypeRepr.of[java.util.SequencedSet[?]]
    )
  }

  override protected def forbiddenName(name: String): Boolean =
    name == "java.lang.System.identityHashCode"
}
