package io.github.sndnv.owe.lint

import org.wartremover.LogLevel
import org.wartremover.WartTraverser
import org.wartremover.WartUniverse

import scala.collection.mutable.ListBuffer
import scala.quoted.Expr
import scala.quoted.Quotes
import scala.quoted.staging

object WartCheck {
  private given staging.Compiler = staging.Compiler.make(getClass.getClassLoader)

  def rejection(wart: DeterminismWart): List[String] =
    List(s"[wartremover:${wart.getClass.getSimpleName.stripSuffix("$")}] ${wart.message}")

  def errors(wart: WartTraverser)(code: Quotes ?=> Expr[Any]): List[String] =
    staging.run {
      val q = summon[Quotes]
      import q.reflect.*
      val collected = ListBuffer.empty[String]
      val universe = new WartUniverse(onlyWarning = false, logLevel = LogLevel.Disable) {
        override type Q = q.type
        override val quotes: Q = q
        override protected def onError(msg: String, pos: quotes.reflect.Position): Unit =
          collected += msg
      }
      wart(universe).traverseTree(code.asTerm)(Symbol.spliceOwner)
      Expr(collected.toList.distinct)
    }
}
