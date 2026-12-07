// scalafmt: { maxColumn = 100 }

resolvers += Classpaths.sbtPluginReleases
resolvers += Resolver.sonatypeCentralSnapshots

scalacOptions += "-Werror"

addSbtPlugin("com.eed3si9n" % "sbt-assembly" % "2.4.2")
addSbtPlugin("com.eed3si9n" % "sbt-buildinfo" % "0.13.2")

addSbtPlugin("com.github.sbt" % "sbt-ci-release" % "1.12.1")
addSbtPlugin("com.github.sbt" % "sbt-matrix-sources" % "0.2.1")
addSbtPlugin("com.github.sbt" % "sbt-native-packager" % "1.11.7")

addSbtPlugin("com.typesafe" % "sbt-mima-plugin" % "1.2.1")

addSbtPlugin("org.scalameta" % "sbt-mdoc" % "2.9.2")
addSbtPlugin("org.scalameta" % "sbt-scalafmt" % "2.6.2")
addSbtPlugin("org.scalameta" % "sbt-native-image" % "0.5.0")
addSbtPlugin("org.scala-js" % "sbt-scalajs" % "1.23.0")
addSbtPlugin("org.scala-native" % "sbt-scala-native" % "0.5.12")

addSbtPlugin("pl.project13.scala" % "sbt-jmh" % "0.4.8")

scalacOptions += "-deprecation"
