package io.github.sndnv.owe.lint

import org.wartremover.WartTraverser
import org.wartremover.WartUniverse

import scala.quoted.Quotes

abstract class DeterminismWart extends WartTraverser {
  def message: String

  protected def forbiddenTypes(using q: Quotes): List[q.reflect.TypeRepr]

  protected def allowedTypes(using q: Quotes): List[q.reflect.TypeRepr]

  protected def forbiddenName(name: String): Boolean

  override def apply(u: WartUniverse): u.Traverser =
    new u.Traverser(this) {
      import q.reflect.*

      private val forbidden = forbiddenTypes
      private val allowed = allowedTypes

      private def isForbidden(tpe: TypeRepr): Boolean =
        !(tpe <:< TypeRepr.of[Null]) && forbidden.exists(tpe <:< _) && !allowed.exists(tpe <:< _)

      override def traverseTree(tree: Tree)(owner: Symbol): Unit =
        tree match {
          case _ if forbiddenName(tree.symbol.fullName.replace("$", "")) => error(tree.pos, message)
          case term: Term if isForbidden(term.tpe.widen)                 => error(tree.pos, message)
          case typeTree: TypeTree if isForbidden(typeTree.tpe)           => error(tree.pos, message)
          case _                                                         => super.traverseTree(tree)(owner)
        }
    }
}
