package io.github.sndnv.owe.runtime.text

import io.github.sndnv.owe.api.core.Fixed
import io.github.sndnv.owe.api.input.Rejection
import io.github.sndnv.owe.api.module.ModuleId
import io.github.sndnv.owe.api.placement.Condition
import io.github.sndnv.owe.api.text.TextArg
import io.github.sndnv.owe.api.text.TextRef
import io.github.sndnv.owe.game.testbed.TestbedModule
import io.github.sndnv.owe.game.testbed.TestbedRejection
import io.github.sndnv.owe.game.testbed.town.TownModule
import io.github.sndnv.owe.game.testbed.town.TownRejection
import io.github.sndnv.owe.runtime.loop.LoopRejection
import io.github.sndnv.owe.runtime.session.SessionRejection
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.util.concurrent.ConcurrentLinkedQueue
import java.util.logging.Handler
import java.util.logging.Level
import java.util.logging.LogRecord
import java.util.logging.Logger
import scala.jdk.CollectionConverters.*
import scala.util.Random

class TextFormatterSpec extends AnyFlatSpec with Matchers {
  import TextFormatterSpec.EngineRejections
  import TextFormatterSpec.formatterOf
  import TextFormatterSpec.logged

  "A TextFormatter" should "have an English text for every engine rejection and default condition label" in {
    val formatter = formatterOf(ModuleId("testbed-transit"))
    val labels = Seq(
      Condition.InBounds(),
      Condition.Free(),
      Condition.Flat(),
      Condition.Height(min = 0, max = 0),
      Condition.Layer(layer = "ground", comparison = Condition.Comparison.Equal, value = "0"),
      Condition.Near(types = Vector.empty, distance = 0),
      Condition.Attached(),
      Condition.AllOf(Vector.empty),
      Condition.AnyOf(Vector.empty),
      Condition.Not(Condition.Free())
    ).map(_.label)

    (EngineRejections ++ labels.map(Rejection.Engine.PlacementBlocked(_))).foreach { rejection =>
      formatter.format(text = rejection.text, language = "en") should not include "owe.rejection."
    }
    labels.foreach(label => formatter.format(text = TextRef(key = s"condition.$label"), language = "en") should not include ".")
    LoopRejection.values.foreach(rejection =>
      formatter.format(text = rejection.text, language = "en") should not include "owe.loop."
    )
    formatter.format(
      text = LoopRejection.NoCheckpoint.text,
      language = "en"
    ) shouldBe "There is no checkpoint at or before this tick"
    SessionRejection.values.foreach { rejection =>
      formatter.format(text = rejection.text, language = "en") should not include "owe.session."
    }
    formatter.format(text = SessionRejection.UnknownOverlay.text, language = "en") shouldBe "Unknown overlay"
    formatter.format(text = Rejection.Engine.NoRoute.text, language = "en") shouldBe "No route"
    formatter.format(text = Rejection.Engine.PlacementBlocked("free").text, language = "en") shouldBe
      "Blocked: the tiles are not free"
  }

  it should "have an English text for every testbed rejection and condition label" in {
    val testbed = formatterOf(TestbedModule.Id)
    val town = formatterOf(TownModule.Id)

    TestbedRejection.values.foreach(rejection => testbed.format(text = rejection.text, language = "en") should not include ".")
    TownRejection.values.foreach(rejection => town.format(text = rejection.text, language = "en") should not include ".")
    testbed.format(text = TestbedRejection.TaxTooHigh.text, language = "en") shouldBe "The tax rate is too high"
    town.format(text = Rejection.Engine.PlacementBlocked("road-access").text, language = "en") shouldBe
      "Blocked: no road nearby"
  }

  it should "format numbers, decimals, plurals and nested texts" in {
    val formatter = formatterOf(ModuleId("text-check"))
    def english(name: String, args: TextArg*): String =
      formatter.format(text = TextRef(key = s"text-check.$name", args = args.toVector), language = "en")

    english("walkers", TextArg.Number(0L)) shouldBe "no walkers"
    english("walkers", TextArg.Number(1L)) shouldBe "one walker"
    english("walkers", TextArg.Number(1234L)) shouldBe "1,234 walkers"
    english("count", TextArg.Number(1234L)) shouldBe "1,234"
    english("amount", TextArg.Decimal(Fixed.ratio(numerator = 3, denominator = 2))) shouldBe "1.5 units"
    english("amount", TextArg.Decimal(Fixed.ratio(numerator = -1, denominator = 4))) shouldBe "-0.25 units"
    english("reason", TextArg.Text(TextRef(key = "text-check.plain"))) shouldBe "Reason: Plain"
    formatter.format(text = Rejection.Engine.PlacementBlocked("road access").text, language = "en") shouldBe
      "Blocked: no road in reach"
  }

  it should "select texts by language and fall back to English" in {
    val formatter = formatterOf(ModuleId("text-check"))
    val plain = TextRef(key = "text-check.plain")
    val count = TextRef(key = "text-check.count", args = Vector(TextArg.Number(1234L)))

    formatter.format(text = plain, language = "de") shouldBe "Schlicht"
    formatter.format(text = plain, language = "de-AT") shouldBe "Schlicht"
    formatter.format(text = count, language = "de") shouldBe "1.234"
    formatter.format(text = plain, language = "fr") shouldBe "Plain"
    formatter.format(text = count, language = "fr") shouldBe "1,234"
    formatter.format(text = plain, language = "!") shouldBe "Plain"
    formatter.format(text = plain, language = "EN") shouldBe "Plain"
  }

  it should "cache only languages that may have tables" in {
    val formatter = formatterOf(ModuleId("text-check"))
    val plain = TextRef(key = "text-check.plain")
    val random = Random(7L)
    val tags = Vector.fill(1000)((1 to 5 + random.nextInt(4)).map(_ => ('a' + random.nextInt(26)).toChar).mkString)

    tags.map(tag => formatter.format(text = plain, language = tag)).distinct shouldBe Vector("Plain")
    formatter.format(text = plain, language = "de") shouldBe "Schlicht"
    formatter.cachedLanguages shouldBe 2
  }

  it should "let a module reword engine texts" in {
    formatterOf(ModuleId("text-check")).format(text = Rejection.Engine.NoRoute.text, language = "en") shouldBe "Nowhere to go"
    formatterOf(TestbedModule.Id).format(text = Rejection.Engine.NoRoute.text, language = "en") shouldBe "No route"
  }

  it should "show the raw key of a missing text" in {
    val formatter = formatterOf(ModuleId("text-check"))
    val missing = TextRef(key = "text-check.missing")

    formatter.format(text = missing, language = "en") shouldBe "text-check.missing"
    formatter.format(text = TextRef(key = "text-check"), language = "en") shouldBe "text-check"
    formatter.format(text = TextRef(key = "text-check.reason", args = Vector(TextArg.Text(missing))), language = "de") shouldBe
      "Reason: text-check.missing"
  }

  it should "reject tables with entries that are not texts or not valid patterns" in {
    the[IllegalArgumentException] thrownBy formatterOf(ModuleId("text-broken-kind")) should have message
      "requirement failed: Text [text-broken-kind.count] in [owe/texts/text-broken-kind/en.conf] must be a string"

    the[IllegalArgumentException] thrownBy formatterOf(ModuleId("text-broken-pattern")) should have message
      "requirement failed: Text [text-broken-pattern.reason] in [owe/texts/text-broken-pattern/en.conf] must be a valid message pattern"
  }

  it should "fall back to English for a language whose table is broken and warn once per language" in {
    val formatter = formatterOf(ModuleId("text-broken-language"))
    val plain = TextRef(key = "text-broken-language.plain")

    val (formatted, records) =
      logged(Seq("de", "fr", "it", "de", "fr", "it").map(language => formatter.format(text = plain, language = language)))

    formatted shouldBe Seq.fill(6)("Plain")
    records.map(record => (record.getLevel, record.getMessage, record.getThrown.getClass.getSimpleName)) shouldBe Vector(
      (Level.WARNING, "Texts for language [de] could not be loaded; English is used instead", "IllegalArgumentException"),
      (Level.WARNING, "Texts for language [fr] could not be loaded; English is used instead", "Parse"),
      (Level.WARNING, "Texts for language [it] could not be loaded; English is used instead", "IllegalArgumentException")
    )
  }

  it should "format texts whose arguments do not fit their pattern in English, else as their raw key, and warn once per text" in {
    val formatter = formatterOf(ModuleId("text-broken-language"))
    val nested = TextArg.Text(TextRef(key = "text-broken-language.plain"))
    val reason = TextRef(key = "text-broken-language.reason", args = Vector(nested))
    val count = TextRef(key = "text-broken-language.count", args = Vector(nested))

    val (formatted, records) = logged(
      Seq(reason -> "es", reason -> "es", count -> "en", count -> "en", reason -> "en").map { case (text, language) =>
        formatter.format(text = text, language = language)
      }
    )

    formatted shouldBe Seq(
      "Reason: Plain",
      "Reason: Plain",
      "text-broken-language.count",
      "text-broken-language.count",
      "Reason: Plain"
    )
    records.map(record => (record.getLevel, record.getMessage, record.getThrown.getClass.getSimpleName)) shouldBe Vector(
      (Level.WARNING, "Text [text-broken-language.reason] could not be formatted for language [es]", "IllegalArgumentException"),
      (Level.WARNING, "Text [text-broken-language.count] could not be formatted for language [en]", "IllegalArgumentException")
    )
  }
}

object TextFormatterSpec {
  val EngineRejections: Seq[Rejection] = Seq(
    Rejection.Engine.UnknownSpace,
    Rejection.Engine.UnknownAction,
    Rejection.Engine.TargetRequired,
    Rejection.Engine.TargetNotAllowed,
    Rejection.Engine.TargetNotAlive,
    Rejection.Engine.TargetInOtherSpace,
    Rejection.Engine.DuplicateInput,
    Rejection.Engine.UnknownEntityType,
    Rejection.Engine.NotPlaceable,
    Rejection.Engine.NoMap,
    Rejection.Engine.OrientationNotAllowed,
    Rejection.Engine.NothingToPlace,
    Rejection.Engine.NothingToDemolish,
    Rejection.Engine.NothingToUndo,
    Rejection.Engine.UndoTargetChanged,
    Rejection.Engine.UnknownSlot,
    Rejection.Engine.SlotNotAllowed,
    Rejection.Engine.SlotTaken,
    Rejection.Engine.HasChildren,
    Rejection.Engine.NoRoute
  )

  def formatterOf(module: ModuleId): TextFormatter =
    TextFormatter(module = module, classLoader = classOf[TextFormatterSpec].getClassLoader)

  def logged[A](action: => A): (A, Vector[LogRecord]) = {
    val records = ConcurrentLinkedQueue[LogRecord]()
    val handler = new Handler {
      override def publish(record: LogRecord): Unit = records.add(record): Unit

      override def flush(): Unit = ()

      override def close(): Unit = ()
    }
    val logger = Logger.getLogger("owe.text")
    logger.addHandler(handler)
    val result =
      try action
      finally logger.removeHandler(handler)
    (result, records.asScala.toVector)
  }
}
