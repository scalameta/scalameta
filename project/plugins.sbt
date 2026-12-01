// scalafmt: { maxColumn = 100 }

resolvers += Resolver.sonatypeCentralSnapshots

addSbtPlugin("com.eed3si9n" % "sbt-assembly" % "2.5.0")
addSbtPlugin("com.eed3si9n" % "sbt-buildinfo" % "0.13.1")

addSbtPlugin("com.github.sbt" % "sbt-matrix-sources" % "0.1.0")
addSbtPlugin("com.github.sbt" % "sbt-unidoc" % "0.6.1")
addSbtPlugin("com.github.sbt" % "sbt-ci-release" % "1.12.1")
addSbtPlugin("com.github.sbt" % "sbt-shading" % "2.1.9")

addSbtPlugin("com.thesamet" % "sbt-protoc" % "1.1.0-RC3")
addSbtPlugin("com.typesafe" % "sbt-mima-plugin" % "1.2.1")

addSbtPlugin("org.scala-js" % "sbt-scalajs" % "1.23.0")
addSbtPlugin("org.scala-native" % "sbt-scala-native" % "0.5.13")
addSbtPlugin("org.scalameta" % "sbt-mdoc" % "2.10.0")
addSbtPlugin("org.scalameta" % "sbt-munit" % "1.3.6")

addSbtPlugin("pl.project13.scala" % "sbt-jmh" % "0.4.8")

// sbt-assembly or sbt-shading might pin an older jarjar-abrams
dependencyOverrides += "com.eed3si9n.jarjarabrams" %% "jarjar-abrams-core" % "1.18.1"
