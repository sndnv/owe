package io.github.sndnv.owe.lint

import scala.quoted.Quotes

object InputOutput extends DeterminismWart {
  override def message: String =
    "I/O is not allowed in the simulation core"

  override protected def forbiddenTypes(using q: Quotes): List[q.reflect.TypeRepr] = Nil

  override protected def allowedTypes(using q: Quotes): List[q.reflect.TypeRepr] = Nil

  override protected def forbiddenName(name: String): Boolean =
    forbiddenNames.contains(name) || forbiddenPrefixes.exists(name.startsWith)

  private val forbiddenNames: Set[String] = Set(
    "scala.Predef.print",
    "scala.Predef.println",
    "scala.Predef.printf",
    "java.lang.System.in",
    "java.lang.System.out",
    "java.lang.System.err",
    "java.lang.System.console",
    "java.lang.System.getLogger",
    "java.lang.Runtime.exec"
  )

  private val forbiddenPrefixes: Seq[String] = Seq(
    "java.io.",
    "java.nio.",
    "java.net.",
    "java.lang.foreign.",
    "java.lang.Process",
    "java.util.logging.",
    "java.util.zip.",
    "java.util.jar.",
    "scala.io.",
    "scala.sys.process.",
    "scala.Console."
  )
}
