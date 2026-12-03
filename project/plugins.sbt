addSbtPlugin("org.scoverage"      % "sbt-scoverage"      % "2.4.4")
addSbtPlugin("com.github.sbt"     % "sbt-license-report" % "1.10.0")
addSbtPlugin("org.scalameta"      % "sbt-scalafmt"       % "2.6.2")
addSbtPlugin("org.wartremover"    % "sbt-wartremover"    % "3.6.3")
addSbtPlugin("com.github.sbt"     % "sbt-jmh"            % "0.4.9")
addSbtPlugin("com.thesamet"       % "sbt-protoc"         % "1.1.0-RC3")
addSbtPlugin("io.stryker-mutator" % "sbt-stryker4s"      % "1.1.1")

libraryDependencies += "com.thesamet.scalapb" %% "compilerplugin" % "0.11.21"

libraryDependencySchemes += "com.thesamet.scalapb" %% "protoc-bridge" % VersionScheme.Always
