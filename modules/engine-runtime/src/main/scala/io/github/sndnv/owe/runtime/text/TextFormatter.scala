package io.github.sndnv.owe.runtime.text

import com.typesafe.config.ConfigFactory
import com.typesafe.config.ConfigParseOptions
import com.typesafe.config.ConfigResolveOptions
import com.typesafe.config.ConfigUtil
import com.typesafe.config.ConfigValueType
import io.github.sndnv.owe.api.core.Fixed
import io.github.sndnv.owe.api.module.ModuleId
import io.github.sndnv.owe.api.text.TextArg
import io.github.sndnv.owe.api.text.TextRef

import java.math.BigDecimal
import java.text.MessageFormat
import java.util.Locale
import scala.collection.immutable.SortedSet
import scala.collection.mutable
import scala.jdk.CollectionConverters.*
import scala.util.Failure
import scala.util.Success
import scala.util.Try

final class TextFormatter(module: ModuleId, classLoader: ClassLoader) {
  private val english: TextFormatter.Language =
    TextFormatter.Language(locale = Locale.ENGLISH, entries = entriesOf(TextFormatter.Fallback))

  private val languages: mutable.TreeMap[String, TextFormatter.Language] =
    mutable.TreeMap(TextFormatter.Fallback -> english)

  private val failed: mutable.TreeSet[(String, String)] = mutable.TreeSet.empty

  private[runtime] def cachedLanguages: Int = languages.size

  def format(text: TextRef, language: String): String = {
    val requested = Locale.forLanguageTag(language).getLanguage
    val code = if (TextFormatter.Languages.contains(requested)) requested else TextFormatter.Fallback
    Try(render(text = text, language = languages.getOrElseUpdate(code, load(code)))) match {
      case Success(formatted) =>
        formatted
      case Failure(error) =>
        if (failed.add(code -> text.key)) {
          TextFormatter.Log.log(
            System.Logger.Level.WARNING,
            s"Text [${text.key}] could not be formatted for language [$code]",
            error
          )
        }
        Try(render(text = text, language = english)).getOrElse(text.key)
    }
  }

  private def load(code: String): TextFormatter.Language =
    Try(entriesOf(code)) match {
      case Success(own) if own.isEmpty =>
        english
      case Success(own) =>
        TextFormatter.Language(locale = Locale.forLanguageTag(code), entries = english.entries ++ own)
      case Failure(error) =>
        TextFormatter.Log.log(
          System.Logger.Level.WARNING,
          s"Texts for language [$code] could not be loaded; English is used instead",
          error
        )
        english
    }

  private def entriesOf(code: String): Map[String, String] =
    Seq(TextFormatter.Engine, module.value).flatMap(owner => tableOf(owner = owner, code = code)).toMap

  private def tableOf(owner: String, code: String): Seq[(String, String)] = {
    val path = s"owe/texts/$owner/$code.conf"
    val locale = Locale.forLanguageTag(code)
    ConfigFactory
      .parseResources(classLoader, path, ConfigParseOptions.defaults().setAllowMissing(true))
      .resolve(ConfigResolveOptions.noSystem())
      .entrySet()
      .asScala
      .toSeq
      .map { entry =>
        val key = ConfigUtil.splitPath(entry.getKey).asScala.mkString(".")
        require(entry.getValue.valueType == ConfigValueType.STRING, s"Text [$key] in [$path] must be a string")
        val pattern = entry.getValue.unwrapped.toString
        require(Try(new MessageFormat(pattern, locale)).isSuccess, s"Text [$key] in [$path] must be a valid message pattern")
        key -> pattern
      }
  }

  private def render(text: TextRef, language: TextFormatter.Language): String =
    language.entries.get(text.key).fold(text.key) { pattern =>
      new MessageFormat(pattern, language.locale).format(text.args.map(javaValue(_, language)).toArray)
    }

  private def javaValue(argument: TextArg, language: TextFormatter.Language): AnyRef =
    argument match {
      case TextArg.Number(value)  => Long.box(value)
      case TextArg.Decimal(value) => BigDecimal.valueOf(value.raw.toLong).divide(TextFormatter.FixedOne)
      case TextArg.Text(nested)   => render(text = nested, language = language)
    }
}

object TextFormatter {
  val Fallback: String = "en"

  val Engine: String = "owe"

  val Log: System.Logger = System.getLogger("owe.text")

  private val FixedOne: BigDecimal = BigDecimal.valueOf(Fixed.fromInt(1).raw.toLong)

  private val Languages: SortedSet[String] = SortedSet.from(Locale.getISOLanguages)

  private final case class Language(locale: Locale, entries: Map[String, String])
}
