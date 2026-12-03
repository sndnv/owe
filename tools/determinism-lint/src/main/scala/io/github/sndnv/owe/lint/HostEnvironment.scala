package io.github.sndnv.owe.lint

import scala.quoted.Quotes

object HostEnvironment extends DeterminismWart {
  override def message: String =
    "host-dependent values are not allowed in simulation code; results must be identical on every machine"

  override protected def forbiddenTypes(using q: Quotes): List[q.reflect.TypeRepr] = Nil

  override protected def allowedTypes(using q: Quotes): List[q.reflect.TypeRepr] = Nil

  override protected def forbiddenName(name: String): Boolean =
    forbiddenNames.contains(name) || forbiddenPrefixes.exists(name.startsWith)

  private val forbiddenNames: Set[String] = Set(
    "java.lang.Runtime.availableProcessors",
    "java.lang.Runtime.maxMemory",
    "java.lang.Runtime.freeMemory",
    "java.lang.Runtime.totalMemory",
    "java.lang.System.getenv",
    "java.lang.System.getProperty",
    "java.lang.System.getProperties",
    "java.lang.System.lineSeparator",
    "java.util.Locale.getDefault",
    "java.util.TimeZone.getDefault",
    "java.time.ZoneId.systemDefault",
    "java.nio.charset.Charset.defaultCharset",
    "scala.sys.package.env",
    "scala.sys.package.props"
  )

  private val forbiddenPrefixes: Seq[String] = Seq(
    "scala.util.Properties"
  )
}
