package io.github.sndnv.owe.architecture

import com.tngtech.archunit.base.DescribedPredicate.not
import com.tngtech.archunit.core.domain.JavaClass.Predicates.resideInAPackage
import com.tngtech.archunit.core.domain.JavaClass.Predicates.resideInAnyPackage
import com.tngtech.archunit.core.domain.JavaClasses
import com.tngtech.archunit.core.importer.ClassFileImporter
import com.tngtech.archunit.lang.ArchRule
import com.tngtech.archunit.lang.syntax.ArchRuleDefinition.noClasses
import com.tngtech.archunit.library.dependencies.SlicesRuleDefinition.slices
import org.scalatest.flatspec.AnyFlatSpec

class ModuleBoundariesSpec extends AnyFlatSpec {
  "The engine API" should "not depend on other modules" in {
    onlyDependsOn(module = "api", allowed = Seq("api")).check(classes)
  }

  "The simulation core" should "only depend on the engine API" in {
    onlyDependsOn(module = "simulation", allowed = Seq("simulation", "api")).check(classes)
  }

  "The engine runtime" should "only depend on the simulation core, the engine API and the protocol" in {
    onlyDependsOn(module = "runtime", allowed = Seq("runtime", "simulation", "api", "protocol")).check(classes)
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

  private val root = "io.github.sndnv.owe"

  private lazy val classes: JavaClasses = new ClassFileImporter().importPackages(root)

  private def onlyDependsOn(module: String, allowed: Seq[String]): ArchRule =
    noClasses()
      .that()
      .resideInAPackage(s"$root.$module..")
      .should()
      .dependOnClassesThat(
        resideInAPackage(s"$root..").and(not(resideInAnyPackage(allowed.map(name => s"$root.$name..")*)))
      )
}
