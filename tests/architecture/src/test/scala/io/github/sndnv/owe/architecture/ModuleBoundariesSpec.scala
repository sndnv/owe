package io.github.sndnv.owe.architecture

import com.tngtech.archunit.base.DescribedPredicate
import com.tngtech.archunit.base.DescribedPredicate.not
import com.tngtech.archunit.core.domain.JavaClass.Predicates.resideInAPackage
import com.tngtech.archunit.core.domain.JavaClass.Predicates.resideInAnyPackage
import com.tngtech.archunit.core.domain.JavaClasses
import com.tngtech.archunit.core.domain.JavaField
import com.tngtech.archunit.core.importer.ClassFileImporter
import com.tngtech.archunit.lang.ArchCondition
import com.tngtech.archunit.lang.ArchRule
import com.tngtech.archunit.lang.syntax.ArchRuleDefinition.noClasses
import com.tngtech.archunit.lang.syntax.ArchRuleDefinition.noFields
import com.tngtech.archunit.library.dependencies.SlicesRuleDefinition.slices
import com.typesafe.config.Config
import com.typesafe.config.ConfigValue
import org.scalatest.flatspec.AnyFlatSpec

import scala.jdk.CollectionConverters.*

class ModuleBoundariesSpec extends AnyFlatSpec {
  import ModuleBoundariesSpec.Clean
  import ModuleBoundariesSpec.Direct
  import ModuleBoundariesSpec.Listed
  import ModuleBoundariesSpec.Optional
  import ModuleBoundariesSpec.Valued

  "The engine API" should "not depend on other modules" in {
    onlyDependsOn(module = "api", allowed = Seq("api")).check(classes)
  }

  "The simulation core" should "only depend on the engine API" in {
    onlyDependsOn(module = "simulation", allowed = Seq("simulation", "api")).check(classes)
  }

  "The engine runtime" should "only depend on the simulation core, the engine API and the protocol" in {
    onlyDependsOn(module = "runtime", allowed = Seq("runtime", "simulation", "api", "protocol")).check(classes)
  }

  "The loopback transport" should "only depend on the engine runtime and the protocol" in {
    onlyDependsOn(module = "transport.loopback", allowed = Seq("transport.loopback", "runtime", "protocol")).check(classes)
  }

  "The WebSocket transport" should "only depend on the engine runtime and the protocol" in {
    onlyDependsOn(module = "transport.ws", allowed = Seq("transport.ws", "runtime", "protocol")).check(classes)
  }

  "Jetty" should "only be used by the WebSocket transport" in {
    noClasses()
      .that()
      .resideOutsideOfPackage(s"$root.transport.ws..")
      .should()
      .dependOnClassesThat()
      .resideInAPackage("org.eclipse.jetty..")
      .check(classes)
  }

  "The protocol" should "not depend on other modules" in {
    onlyDependsOn(module = "protocol", allowed = Seq("protocol")).check(classes)
  }

  "Game modules" should "only depend on the engine API" in {
    onlyDependsOn(module = "game", allowed = Seq("game", "api")).check(classes)
  }

  they should "not depend on each other" in {
    slices()
      .matching(s"$root.game.(*)..")
      .should()
      .notDependOnEachOther()
      .check(classes)
  }

  "The app" should "only depend on the engine runtime, the simulation core, the engine API, the WebSocket transport and game modules" in {
    onlyDependsOn(module = "app", allowed = Seq("app", "runtime", "simulation", "api", "transport.ws", "game")).check(classes)
  }

  "Configuration" should "only be loaded by the engine runtime and the app" in {
    noClasses()
      .that()
      .resideOutsideOfPackages(s"$root.runtime..", s"$root.app..")
      .should()
      .dependOnClassesThat()
      .haveFullyQualifiedName("com.typesafe.config.ConfigFactory")
      .check(classes)
  }

  it should "not reach the simulation core" in {
    noClasses()
      .that()
      .resideInAPackage(s"$root.simulation..")
      .should()
      .dependOnClassesThat()
      .resideInAPackage("com.typesafe.config..")
      .check(classes)
  }

  it should "not be kept in fields, not even inside other types" in {
    configFields.check(classes.that(not(resideInAPackage(s"$root.architecture.."))))
  }

  it should "be found in fields that keep it directly or inside other types" in {
    Seq(classOf[Direct], classOf[Optional], classOf[Listed], classOf[Valued]).foreach { holder =>
      assertThrows[AssertionError](configFields.check(new ClassFileImporter().importClasses(holder)))
    }
    configFields.check(new ClassFileImporter().importClasses(classOf[Clean]))
  }

  private val root = "io.github.sndnv.owe"

  private lazy val classes: JavaClasses = new ClassFileImporter().importPackages(root)

  private val configFields: ArchRule =
    noFields().should(
      ArchCondition.from[JavaField](
        DescribedPredicate.describe[JavaField](
          "keep Typesafe Config types",
          field => field.getType.getAllInvolvedRawTypes.asScala.exists(_.getPackageName.startsWith("com.typesafe.config"))
        )
      )
    )

  private def onlyDependsOn(module: String, allowed: Seq[String]): ArchRule =
    noClasses()
      .that()
      .resideInAPackage(s"$root.$module..")
      .should()
      .dependOnClassesThat(
        resideInAPackage(s"$root..").and(not(resideInAnyPackage(allowed.map(name => s"$root.$name..")*)))
      )
}

object ModuleBoundariesSpec {
  final class Direct(val config: Config)

  final class Optional(val config: Option[Config])

  final class Listed(val configs: Vector[Config])

  final class Valued(val value: ConfigValue)

  final class Clean(val name: String, val values: Vector[Int])
}
