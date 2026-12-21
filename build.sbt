import sbt.Keys.*

import scala.sys.process.Process
import scala.sys.process.ProcessLogger
import scala.util.Try

lazy val projectName = "owe"

lazy val projectOrganization = "io.github.sndnv"

ThisBuild / organization := projectOrganization
ThisBuild / licenses     := Seq("Apache-2.0" -> uri("https://www.apache.org/licenses/LICENSE-2.0"))
ThisBuild / scalaVersion := "3.9.0"

ThisBuild / coverageMinimumStmtTotal   := 100
ThisBuild / coverageMinimumBranchTotal := 100
ThisBuild / coverageFailOnMinimum      := true

ThisBuild / licenseCheckAllow    := Seq(LicenseCategory.Apache, LicenseCategory.MIT, LicenseCategory.BSD)
ThisBuild / licenseDepExclusions := { case DepModuleInfo(`projectOrganization`, _, _) => true }

lazy val versions = (
  scalapbJson = "0.12.3",
  jackson = "2.23.0",
  scalaTest = "3.2.20",
  archUnit = "1.5.1",
  commonsRng = "1.7",
  fastutil = "8.5.19",
  typesafeConfig = "1.4.10",
  jetty = "12.1.16",
  slf4j = "2.0.20",
  nodeImage = "docker.io/library/node:26.15.1-alpine3.25@sha256:5f34ae846dc28d3666d2929d94301a3cf79ca946c36f467525ee869dfb171e33",
  jdk = "25"
)

@transient
lazy val nodeTest = taskKey[Unit]("Runs the debug client's tests with Node in a container")

lazy val root = Project(id = projectName, base = file("."))
  .aggregate(
    engineApi,
    simulationCore,
    engineRuntime,
    protocol,
    transportLoopback,
    transportWs,
    assetCodecs,
    converters,
    gameTestbed,
    gameAquila,
    gameBenu,
    frontendDebugWeb,
    app,
    bench,
    determinismLint,
    architectureTests
  )

lazy val engineApi = Project(id = "engine-api", base = file("./modules/engine-api"))
  .settings(commonSettings)
  .settings(lintedWith(simulationWarts))
  .settings(mutationTested)
  .settings(
    libraryDependencies ++= Seq(
      "com.typesafe" % "config" % versions.typesafeConfig
    )
  )

lazy val simulationCore = Project(id = "simulation-core", base = file("./modules/simulation-core"))
  .settings(commonSettings)
  .settings(lintedWith(simulationWarts ++ simulationCoreWarts))
  .settings(mutationTested)
  .settings(
    libraryDependencies ++= Seq(
      "org.apache.commons" % "commons-rng-core" % versions.commonsRng,
      "it.unimi.dsi"       % "fastutil-core"    % versions.fastutil
    )
  )
  .dependsOn(engineApi)

lazy val engineRuntime = Project(id = "engine-runtime", base = file("./modules/engine-runtime"))
  .settings(commonSettings)
  .settings(mutationTested)
  .settings(
    libraryDependencySchemes += "com.thesamet.scalapb" %% "scalapb-runtime" % VersionScheme.Always
  )
  .dependsOn(simulationCore, protocol, gameTestbed % Test)

lazy val protocol = Project(id = "protocol", base = file("./modules/protocol"))
  .settings(commonSettings)
  .settings(
    libraryDependencies ++= Seq(
      "com.thesamet.scalapb"      %% "scalapb-json4s"   % versions.scalapbJson,
      "com.fasterxml.jackson.core" % "jackson-databind" % versions.jackson
    ),
    Compile / PB.targets  := Seq(
      scalapb.gen(flatPackage = true) -> (Compile / sourceManaged).value / "scalapb"
    ),
    scalacOptions += "-Wconf:src=.*/src_managed/.*:s",
    coverageExcludedFiles := ".*/src_managed/.*",
    Test / unmanagedResourceDirectories += (frontendDebugWeb / baseDirectory).value / "src" / "test" / "contract"
  )

lazy val transportLoopback = Project(id = "transport-loopback", base = file("./modules/transport-loopback"))
  .settings(commonSettings)
  .dependsOn(engineRuntime, gameTestbed % Test)

lazy val transportWs = Project(id = "transport-ws", base = file("./modules/transport-ws"))
  .settings(commonSettings)
  .settings(
    libraryDependencies ++= Seq(
      "org.eclipse.jetty"           % "jetty-server"                 % versions.jetty,
      "org.eclipse.jetty.websocket" % "jetty-websocket-jetty-server" % versions.jetty
    )
  )
  .dependsOn(engineRuntime, gameTestbed % Test)

lazy val assetCodecs = Project(id = "asset-codecs", base = file("./modules/asset-codecs"))
  .settings(commonSettings)

lazy val converters = Project(id = "converters", base = file("./modules/converters"))
  .settings(commonSettings)

lazy val gameTestbed = Project(id = "game-testbed", base = file("./modules/game-testbed"))
  .settings(commonSettings)
  .settings(lintedWith(simulationWarts))
  .dependsOn(engineApi, simulationCore % Test)

lazy val gameAquila = Project(id = "game-aquila", base = file("./modules/game-aquila"))
  .settings(commonSettings)
  .settings(lintedWith(simulationWarts))
  .dependsOn(engineApi)

lazy val gameBenu = Project(id = "game-benu", base = file("./modules/game-benu"))
  .settings(commonSettings)
  .settings(lintedWith(simulationWarts))
  .dependsOn(engineApi)

lazy val frontendDebugWeb = Project(id = "frontend-debug-web", base = file("./modules/frontend-debug-web"))
  .settings(
    autoScalaLibrary := false,
    crossPaths       := false,
    coverageEnabled  := false,
    nodeTest         := {
      val log     = streams.value.log
      val tested  = Seq("protocol", "replica", "camera", "client")
      val command = Seq(
        "podman",
        "run",
        "--rm",
        "--network=none",
        "-v",
        s"${baseDirectory.value.getAbsolutePath}:/client:ro",
        "-w",
        "/client",
        versions.nodeImage,
        "node",
        "--test",
        "--experimental-test-coverage",
        "--test-coverage-lines=100",
        "--test-coverage-branches=100",
        "--test-coverage-functions=100"
      ) ++ tested.map(name => s"--test-coverage-include=src/main/resources/owe/debug/$name.js") :+ "src/test/js/**/*.test.js"
      val exit    = Try(Process(command).!(ProcessLogger(line => log.info(line), line => log.warn(line)))).fold(
        error => throw new MessageOnlyException(s"Podman could not be started [${error.getMessage}]"),
        code => code
      )
      if (exit != 0) throw new MessageOnlyException(s"Node tests failed with exit code [$exit]")
    }
  )

lazy val app = Project(id = "app", base = file("./modules/app"))
  .settings(commonSettings)
  .settings(
    libraryDependencies ++= Seq(
      "org.slf4j" % "slf4j-jdk14" % versions.slf4j % Runtime
    ),
    run / fork          := true,
    run / baseDirectory := (ThisBuild / baseDirectory).value
  )
  .dependsOn(engineRuntime, transportWs, gameTestbed, frontendDebugWeb)

lazy val bench = Project(id = "bench", base = file("./bench"))
  .settings(commonSettings)
  .settings(
    coverageEnabled        := false,
    licenseCheckExclusions := { case DepModuleInfo("org.openjdk.jmh", _, _) => true }
  )
  .dependsOn(gameTestbed, simulationCore, engineRuntime)
  .enablePlugins(JmhPlugin)

lazy val determinismLint = Project(id = "determinism-lint", base = file("./tools/determinism-lint"))
  .settings(commonSettings)
  .settings(
    libraryDependencies ++= Seq(
      ("org.wartremover" % "wartremover"    % Wart.PluginVersion).cross(CrossVersion.full),
      "org.scala-lang"  %% "scala3-staging" % scalaVersion.value % Test,
      "it.unimi.dsi"     % "fastutil-core"  % versions.fastutil  % Test
    ),
    Test / parallelExecution := false
  )

lazy val architectureTests = Project(id = "architecture-tests", base = file("./tests/architecture"))
  .settings(commonSettings)
  .settings(
    libraryDependencies ++= Seq(
      "com.tngtech.archunit" % "archunit" % versions.archUnit % Test
    )
  )
  .dependsOn(
    engineApi,
    simulationCore,
    engineRuntime,
    protocol,
    transportLoopback,
    transportWs,
    assetCodecs,
    converters,
    gameTestbed,
    gameAquila,
    gameBenu,
    app
  )

lazy val simulationWarts =
  Seq("FloatingPoint", "Randomness", "WallClock", "Concurrency", "HashOrderedCollections", "HostEnvironment")

lazy val simulationCoreWarts = Seq("InputOutput")

def lintedWith(warts: Seq[String]): Seq[Def.Setting[?]] = Def.settings(
  WartRemover.dependsOnLocalProjectWarts(determinismLint),
  wartremoverFailIfWartLoadError := true,
  Compile / compile / wartremoverErrors ++= warts.map(wart => Wart.custom(s"io.github.sndnv.owe.lint.$wart"))
)

lazy val mutationTested: Seq[Def.Setting[?]] = Def.settings(
  strykerExcludedMutations := Seq("StringLiteral"),
  strykerThresholdsHigh    := 96,
  strykerThresholdsLow     := 96,
  strykerThresholdsBreak   := 95,
  strykerConcurrency       := Math.max(1, sys.runtime.availableProcessors() * 3 / 4)
)

lazy val commonSettings = Seq(
  Test / logBuffered := false,
  coverageDataDir    := (Compile / classDirectory).value,
  Compile / packageBin / mappings ~= (_.filterNot { case (_, path) =>
    path.startsWith("scoverage-") || path.startsWith("coverage-report")
  }),
  libraryDependencies ++= Seq(
    "org.scalatest" %% "scalatest" % versions.scalaTest % Test
  ),
  scalacOptions ++= Seq(
    "-encoding",
    "UTF-8",
    "-unchecked",
    "-deprecation",
    "-feature",
    "-Werror",
    "-Wunused:all",
    "-Wvalue-discard",
    "-Wsafe-init",
    "-Wshadow:all",
    "-no-indent",
    "-old-syntax",
    "-java-output-version",
    versions.jdk
  ),
  Test / scalacOptions -= "-Wsafe-init"
)

addCommandAlias(
  name = "qa",
  value =
    "; clean; scalafmtSbtCheck; scalafmtCheckAll; licenseCheck; frontend-debug-web/nodeTest; coverage; testFull; coverageReport; coverageAggregate; bench/Jmh/compile"
)

addCommandAlias(
  name = "mutation",
  value = "; clean; coverageOff; simulation-core/stryker; engine-api/stryker; engine-runtime/stryker"
)
