import org.scalameta.build.Extensions._
import org.scalameta.build.ScalaPB._
import org.scalameta.build.Versions._
import org.scalameta.build._

import sbt.io.IO

import java.io._

import scala.xml.transform.{RewriteRule, RuleTransformer}
import scala.xml.{Node => XmlNode, NodeSeq => XmlNodeSeq, _}

import complete.DefaultParsers._

def isCI = System.getenv("CI") != null

def all(seq: Iterable[String]) = seq.mkString("; ", "; ", "")
/* A forced switch stays in the session, and the steps of one CI job share the sbt server.
 * reload gives each project its own version back; another ++ sets one for every project. */
def forVersions(task: String, ver: Seq[String]) = all(ver.map(v => s"++$v!; $task") :+ "reload")

/**
 * Generates the aliases CI calls for 2.12 and 2.13:
 *   - testsSemanticdb2_12 runs the published patch
 *   - tests2_12_other and testsSemanticdb2_12_other run the patches above it, lowest first
 */
def testAliasesFor(patches: Seq[String]*) = patches.flatten
  .groupBy(v => CrossVersion.binaryScalaVersion(v).replace('.', '_')).toSeq
  .flatMap { case (ver, vs) =>
    val (published, unpublished) = vs.partition(PublishedScalaVersions.contains)
    val res = Seq.newBuilder[Def.Setting[?]]
    val other = ver + "_other"

    // tests has a row per published patch, so a switch reaches the others
    res ++= addCommandAlias(s"tests" + other, forVersions(s"tests$ver/testFull", unpublished))

    // testsSemanticdb has a row per patch, so a step names the row and switches nothing
    def semanticdb(vs: Seq[String]) = all(vs.map(v => s"${testsSemanticdb.jvm(v).id}/testFull"))
    res ++= addCommandAlias(s"testsSemanticdb" + other, semanticdb(unpublished))
    /* the newest JDK reads class files the published patch's asm does not, so the job that
     * names a JDK pairs it with the newest patch rather than the one that publishes */
    res ++= addCommandAlias(s"testsSemanticdb${ver}_latest", semanticdb(Seq(getLatest(vs))))
    if (published.nonEmpty) res ++= addCommandAlias("testsSemanticdb" + ver, semanticdb(published))

    res.result()
  }

/**
 * Generates two aliases per graph: one runs every Scala 3 row, the other runs the rows past the
 * pre-merge pair. A version added to Scala3Rows lands in both, so it changes no workflow file.
 */
def scala3Aliases(names: String*) = names.flatMap { name =>
  def testEach(rows: Iterable[(String, String)]) = all(rows.map { case (_, label) =>
    s"$name$label/testFull"
  })
  addCommandAlias(s"${name}3", testEach(Scala3Rows)) ++
    addCommandAlias(s"${name}3_other", testEach(Scala3PostMerge))
}

/* Runs mima for every row that builds this version and has a release to compare against. Only a
 * published JVM row gets a baseline, so the build knows the rows and no list here can go stale. */
def mimaPublished = Command.single("mimaPublished") { (state, version) =>
  val extracted = Project.extract(state)
  val rows = extracted.structure.allProjectRefs.filter(ref =>
    extracted.getOpt(ref / mimaPreviousArtifacts).exists(_.nonEmpty) &&
      extracted.getOpt(ref / scalaVersion).contains(version),
  )
  state.log.info(s"mima checks ${rows.map(_.project).mkString(", ")}")
  rows.map(ref => s"${ref.project}/mimaReportBinaryIssues").toList ::: state
}

/* Documents the rows a worker has already built, so scaladoc reuses their classes instead of
 * compiling them again. A row whose doc no artifact carries is left out. */
def docFor = Command.args("docFor", "<platform> <version>") { (state, args) =>
  val Seq(prefix, version) = args
  val extracted = Project.extract(state)
  val rows = extracted.structure.allProjectRefs.filter(ref =>
    extracted.getOpt(ref / scalaVersion).contains(version) &&
      extracted.getOpt(ref / Compile / packageDoc / publishArtifact).contains(true) &&
      // a platform names the Scala.js or Native major version too, as in sjs1 and native0.5
      extracted.getOpt(ref / platform).exists(_.startsWith(prefix)),
  ).map(_.project).sorted
  state.log.info(s"doc for $prefix $version: ${rows.mkString(", ")}")
  rows.map(row => s"$row/doc").toList ::: state
}

/** A backport release names one patch. */
def releaseSemanticdbFor(s: State, version: String): State = requireBackport(s)(
  if (AllScala2Versions.contains(version)) semanticdbRows(s)(version).toList ::: s
  else {
    s.log.error(s"$version is not a version this build validates")
    s.fail
  },
)

/**
 * Returns `run` in backport mode, and otherwise logs a refusal and returns a failed `state`. sbt
 * reads the mode when the build loads, so only a JVM started with the property has it.
 */
def requireBackport(state: State)(run: => State): State =
  if (sys.props.contains("backport.release")) run
  else {
    val command = state.currentCommand.fold("the command")(_.commandLine)
    state.log.error(
      s"$command needs backport mode: run sbt shutdown, start sbt --server -Dbackport.release=1, " +
        s"and run $command in it",
    )
    state.fail
  }

/**
 * Publishes the binary modules of this commit as a local release of a version that no release has,
 * then checks the artifacts that the full-cross rows build against them in backport mode.
 */
def testsSemanticdbBackport = Command.command("testsSemanticdbBackport") { state =>
  requireBackport(state) {
    val extracted = Project.extract(state)
    val refs = extracted.structure.allProjectRefs
    // the rows of a release that a 2.13 full-cross row depends on
    val rows = refs.filter { ref =>
      def is[A](key: SettingKey[A], value: A) = extracted.getOpt(ref / key).contains(value)
      is(scalaVersion, PublishedScala213) && is(platform, "jvm") && is(publishArtifact, true) &&
      !is(crossVersion, CrossVersion.full)
    }
    state.log.info(s"backport check publishes ${rows.map(_.project).sorted.mkString(", ")}")
    val settings = refs.map(_ / version := "0.0.0-backport") ++
      rows.map(_ / Compile / packageDoc / publishArtifact := false)
    val published = rows.foldLeft(extracted.appendWithSession(settings, state))((s, ref) =>
      Project.extract(s).runTask(ref / publishLocal, s)._1,
    )
    val tests = testsSemanticdb.jvm(LatestScala213)
    val suite = "scala.meta.tests.semanticdb.ArtifactsSuite"
    val (s, names) = Project.extract(published).runTask(tests / Test / definedTestNames, published)
    // testOnly passes when no suite matches
    if (names.contains(suite)) s"${tests.id}/testOnly $suite" :: s
    else {
      s.log.error(s"${tests.id} has no $suite")
      s.fail
    }
  }
}

def helloContributor(): Unit = println(
  """|Welcome to the Scalameta build! You probably don't want to run `sbt test` since
     |that will take a long time to complete.  More likely, you want to run `tests/test`.
     |For more productivity tips, please read CONTRIBUTING.md.
     |""".stripMargin,
)

// ==========================================
// Projects
// ==========================================

def saveGuardColon =
  s"${tests.jvm(PublishedScala213).id}/Test/runMain scala.meta.tests.parsers.dotty.GuardColonSuite"

def rootSettings = Def.settings(
  sharedSettings,
  name := "scalametaRoot",
  nonPublishableSettings,
  crossScalaVersions := Nil,
  addCommandAlias("benchAll", benchAll.command),
  addCommandAlias("benchLSP", benchLSP.command),
  addCommandAlias("benchQuick", benchQuick.command),
  // clean the projects whose classes hold the expansions of our macros
  addCommandAlias(
    "rebuildMacros",
    all(Seq(trees2, scala3TreeLiftsCodeGen, tests).flatMap(_.allProjects()).map(_._1.id + "/clean")),
  ),
  testAliasesFor(Scala213Versions, Scala212Versions),
  scala3Aliases("tests", "testsJS", "testsNative", "semanticdbDotc", "testsSemanticdbSymtab"),
  commands += mimaPublished,
  addCommandAlias("mima2_13", "mimaPublished " + PublishedScala213),
  addCommandAlias("mima2_12", "mimaPublished " + PublishedScala212),
  addCommandAlias("mima3_lts", "mimaPublished " + Scala3Published),
  commands += docFor,
  addCommandAlias("doc2_12", "docFor jvm " + PublishedScala212),
  addCommandAlias("docJS2_13", "docFor sjs " + PublishedScala213ForJS),
  addCommandAlias("doc3_lts", "docFor jvm " + Scala3Published),
  addCommandAlias("docNative3_lts", "docFor native " + Scala3Published),
  commands += Command.single("releaseSemanticdbFor")((s, version) => releaseSemanticdbFor(s, version)),
  commands += testsSemanticdbBackport,
  commands += Command.command("mima")(s => "mimaReportBinaryIssues" :: s),
  commands += Command.command("download-scala-library") { s =>
    val out = file("target/scala-library")
    val arc = uri(s"https://github.com/scala/scala/archive/v$LatestScala213.zip").toURL
    val pat = s"scala-$LatestScala213/src/library/*"
    IO.unzipURL(arc, toDirectory = out, filter = pat, preserveLastModified = false)
    s
  },
  commands += Command.command("save-expect")(s =>
    // run Scala 2.13 last: both versions save the shared expect files
    LatestScala2.foldRight(saveGuardColon :: s) { case (version, s) =>
      s"${semanticdbScalacPlugin.jvm(version).id}/compile" ::
        s"${semanticdbIntegration.jvm(version).id}/compile" ::
        s"${testsSemanticdb.jvm(version).id}/Test/runMain scala.meta.tests.semanticdb.SaveExpectTest" ::
        s
    },
  ),
  commands += Command.command("save-manifest")(s =>
    s"${testsSemanticdb.jvm(LatestScala213).id}/Test/runMain scala.meta.tests.semanticdb.SaveManifestTest" ::
      s,
  ),
  commands += Command.command("save-dotc")(s =>
    s"${semanticdbDotc.jvm(Scala3Published).id}/Test/runMain scala.meta.tests.semanticdb.dotc.SaveDotc" ::
      s,
  ),
  // can also be used to ensure sbt server has started
  commands += Command.command("whoami") { s =>
    s.log.info(s"Welcome to scalameta ${Project.extract(s).get(version)}")
    s
  },
  // `sbt test` at the root would take hours, so print advice instead of running it
  Test / test := {
    helloContributor()
    TestResult.Passed
  },
  Test / testOnly := {
    helloContributor()
    TestResult.Passed
  },
  Test / testOnly / aggregate := false,
  Test / test / aggregate := false,
  packagedArtifacts := Def.uncached(Map.empty),
  ScalaUnidoc / unidoc / unidocProjectFilter := inAnyProject,
  console := (scalameta.jvmCompile(PublishedScala213) / console).value,
)

lazy val scalametaRoot = rootProject.withId("scalameta-root").autoAggregate
  .enablePlugins(ScalaUnidocPlugin).settings(rootSettings)

Global / resolvers +=
  "scala-integration".at("https://scala-ci.typesafe.com/artifactory/scala-integration/")

/* ======================== SEMANTICDB ======================== */
lazy val semanticdbScalacCore = projectMatrix.in(file("semanticdb/scalac/library")).settings(
  moduleName := "semanticdb-scalac-core",
  sharedSettings,
  publishJvmSettings,
  fullCrossVersionSettings,
  mimaPreviousArtifacts := Set.empty,
  buildInfoPackage := "scala.meta.internal.semanticdb.scalac",
  buildInfoKeys := Seq[BuildInfoKey](scalaVersion),
  description := "Library to generate SemanticDB from Scalac 2.x internal data structures",
  libraryDependencies += "org.scala-lang" % "scala-compiler" % scalaVersion.value,
  // @unroll keeps SemanticdbConfig's synthetic apply/copy/ctor binary-compatible
  // when fields are added, so mismatched semanticdb-scalac versions (e.g. scalafix
  // vs. sbt) don't fail with NoSuchMethodError. See #4640.
  libraryDependencies +=
    compilerPlugin(("com.lihaoyi" % "unroll-plugin" % "0.3.0").cross(CrossVersion.full)),
  // exclude scala-library: the annotation pom pins a newer patch that would trip
  // SIP-51 on the earliest cross-built Scala versions.
  libraryDependencies +=
    ("com.lihaoyi" %% "unroll-annotation" % "0.3.0").exclude("org.scala-lang" % "scala-library"),
).crossFullJvm(AllScala2Versions, deps = Seq(semanticdbSymtab, semanticdbShared, io))
  .enablePlugins(BuildInfoPlugin)

def semanticdbSharedSettings = Def.settings(
  moduleName := "semanticdb-shared",
  sharedSettings,
  libraryDependencies += {
    val ver = if (isScala3.value) PublishedScala213 else scalaVersion.value
    "org.scala-lang" % "scalap" % ver
  },
  protobufSettings,
  description := "Library defining SemanticDB data structures",
)

lazy val semanticdbShared = projectMatrix.in(file("semanticdb/semanticdb"))
  .settings(semanticdbSharedSettings).dependsOn(scalameta)
  .crossAllPublished(TestedScalaVersions, PublishedScalaVersions)

lazy val semanticdbSymtab = projectMatrix.in(file("semanticdb/symtab")).settings(
  moduleName := "semanticdb-symtab",
  sharedSettings,
  description := "Library to read SemanticDB symbols from a classpath",
  libraryDependencies += {
    // Scala 3 needs only its asm, and only the newest asm reads the class files of the newest JDK
    val ver = if (isScala3.value) LatestScala213 else scalaVersion.value
    "org.scala-lang" % "scala-compiler" % ver
  },
).crossJvm(
  TestedScalaVersions,
  publishJvmFor(PublishedScalaVersions),
  mimaPreviousArtifacts := Set.empty,
).dependsOn(semanticdbShared)

lazy val semanticdbDotc = projectMatrix.in(file("semanticdb/dotc")).configs(SemanticdbDotc.DotcGen)
  .settings(sharedBaseSettings, SemanticdbDotc.settings).crossJvm(
    Scala3Rows.map(_._1),
    if (Platforms.shouldBuildPlatform(Platforms.JVM)) publishableSettings
    else nonPublishableSettings,
  ).dependsOn(semanticdbShared % Test)

lazy val semanticdbScalacPlugin = projectMatrix.in(file("semanticdb/scalac/plugin")).settings(
  moduleName := "semanticdb-scalac",
  description := "Scalac 2.x compiler plugin that generates SemanticDB on compile",
  sharedSettings,
  publishJvmSettings,
  mimaPreviousArtifacts := Set.empty,
  mergeSettings,
  fullCrossVersionSettings,
  pomPostProcess := { node =>
    new RuleTransformer(new RewriteRule {
      private def isAbsorbedDependency(node: XmlNode): Boolean = {
        def isArtifactId(node: XmlNode, fn: String => Boolean) = node.label == "artifactId" &&
          fn(node.text)
        node.label == "dependency" &&
        node.child.exists(child => isArtifactId(child, _.startsWith("semanticdb-scalac-core")))
      }
      override def transform(node: XmlNode): XmlNodeSeq = node match {
        case e: Elem if isAbsorbedDependency(node) =>
          Comment("the dependency that was here has been absorbed via sbt-assembly")
        case _ => node
      }
    }).transform(node).head
  },
).crossFullJvm(AllScala2Versions).dependsOn(semanticdbScalacCore)

lazy val semanticdbMetac = projectMatrix.in(file("semanticdb/metac")).settings(
  moduleName := "metac", // that was name chosen originally, must keep it
  sharedSettings,
  publishJvmSettings,
  fullCrossVersionSettings,
  mimaPreviousArtifacts := Set.empty,
  description := "Scalac 2.x launcher that generates SemanticDB on compile",
  libraryDependencies += "org.scala-lang" % "scala-compiler" % scalaVersion.value,
  mainClass := Some("scala.meta.cli.Metac"),
).crossFullJvm(AllScala2Versions).dependsOn(semanticdbScalacPlugin)

lazy val semanticdbMetap = projectMatrix.in(file("semanticdb/metap")).settings(
  moduleName := "semanticdb-metap",
  sharedSettings,
  publishJvmSettings,
  fullCrossVersionSettings,
  mimaPreviousArtifacts := Set.empty,
  description := "Prints SemanticDB files",
  mainClass := Some("scala.meta.cli.Metap"),
).crossFullJvm(AllScala2Versions, deps = Seq(semanticdbShared))

lazy val semanticdbMetacp = projectMatrix.in(file("semanticdb/metacp")).settings(
  moduleName := "semanticdb-metacp",
  sharedSettings,
  publishJvmSettings,
  fullCrossVersionSettings,
  mimaPreviousArtifacts := Set.empty,
  description := "Generates SemanticDB files for a classpath",
  mainClass := Some("scala.meta.cli.Metacp"),
).crossFullJvm(AllScala2Versions).dependsOn(semanticdbScalacCore)

/* ============== CODEGEN FOR SCALA 3 QUASIQUOTES, TRANSVERSERS ============= */
lazy val scala3TreeLiftsMacro = projectMatrix.in(file("scala3-tree-lifts/macro"))
  .settings(enableMacros, nonPublishableSettings, source3Settings).crossJvm(Seq(PublishedScala213))
  .dependsOn(trees, common)

lazy val scala3TreeLiftsCodeGen = projectMatrix.in(file("scala3-tree-lifts/impl")).settings(
  libraryDependencies += "com.github.scopt" %% "scopt" % "4.1.0",
  nonPublishableSettings,
  source3Settings,
).crossJvm(Seq(PublishedScala213)).dependsOn(scala3TreeLiftsMacro)

/* ======================== SCALAMETA ======================== */
lazy val common2 = projectMatrix.in(file("scalameta/common2")).settings(
  moduleName := "common2",
  sharedSettings,
  enableHardcoreMacros,
  buildInfoPackage := "scala.meta.internal",
  buildInfoKeys := Seq[BuildInfoKey](version),
).crossAllPublished(PublishedScala2).enablePlugins(BuildInfoPlugin)

lazy val common = projectMatrix.in(file("scalameta/common")).settings(
  moduleName := "common",
  sharedSettings,
  libraryDependencies += "com.lihaoyi" %% "sourcecode" % "0.4.6",
  description := "Bag of private and public helpers used in scalameta APIs and implementations",
  enableMacros,
).crossAllPublished(TestedScalaVersions, PublishedScalaVersions).dependsOn(common2)

lazy val io = projectMatrix.in(file("scalameta/io"))
  .settings(moduleName := "io", sharedSettings, description := "Scalameta IO abstractions")
  .crossAllPublished(PublishedScala2)

lazy val trees2 = projectMatrix.in(file("scalameta/trees2")).settings(
  moduleName := "trees2",
  sharedSettings,
  // NOTE: uncomment this to update ast.md
  // scalacOptions += "-Xprint:typer",
  enableHardcoreMacros,
  mergedModule(projects2 = { base =>
    val scalameta = base / "scalameta"
    List("tokenizers2", "tokens2", "dialects2", "inputs2").map(scalameta / _)
  }),
  libraryDependencies += "org.portable-scala" %% "portable-scala-reflect" % "1.1.3",
).crossAllPublished(PublishedScala2).dependsOn(common2, io)

lazy val trees = projectMatrix.in(file("scalameta/trees")).settings(
  moduleName := "trees",
  sharedSettings,
  description := "Scalameta abstract syntax trees",
  enableHardcoreMacros,
  libraryDependencies += "com.lihaoyi" %% "fastparse" % { if (isScala212.value) "3.1.0" else "3.1.1" },
  mergedModule(projects = { base =>
    val scalameta = base / "scalameta"
    List("tokenizers").map(scalameta / _)
  }),
) // NOTE: tokenizers needed for Tree.tokens when Tree.pos.isEmpty
  .crossAllPublished(TestedScalaVersions, PublishedScalaVersions).shaded
  .dependsOn(common, io, trees2)

def parsersJsSettings = Def.settings(
  publishJsFor(PublishedScalaVersions),
  // has to agree with the "type" NpmPackage writes into package.json
  scalaJSLinkerConfig ~= { _.withModuleKind(ModuleKind.CommonJSModule) },
  NpmPackage.settings(
    pkgName = "scalameta-parsers",
    pkgDescription = "Library to parse Scala programs",
    pkgRepository = "https://github.com/scalameta/scalameta",
    pkgAuthor = "scalameta",
    pkgLicense = "BSD-3-Clause",
    pkgKeywords = Seq("scala", "parser"),
    pkgHomepage = "https://scalameta.org/",
    pkgReadme = file("README.npm.md"),
  ),
)

lazy val parsers = projectMatrix.in(file("scalameta/parsers")).settings(
  moduleName := "parsers",
  sharedSettings,
  description := "Scalameta APIs for parsing and their baseline implementation",
  enableHardcoreMacros,
  mergedModule(
    base => List(base / "scalameta" / "quasiquotes", base / "scalameta" / "transversers"),
    base => List(base / "scalameta" / "transversers2"),
  ),
  Compile / sourceGenerators += Def.taskDyn {
    if (isScala3.value) {
      val args = Seq(
        "treelifts" -> "TreeLifts.scala",
        "traversers" -> "Traversers.scala",
        "transformers" -> "Transformers.scala",
      )
      val outDir = (Compile / sourceManaged).value / "generated"
      val opts = s"--dir=${outDir.getAbsolutePath}" +: args.map { case (k, v) => s"--$k=$v" }
      val config = scala3TreeLiftsCodeGen.jvmCompile(PublishedScala213)
      Def.task {
        implicit val conv: xsbti.FileConverter = fileConverter.value
        val cp = (config / fullClasspath).value.files
        // runner waits for the process to finish, whereas Compile / runMain doesn't
        (config / runner).value.run("org.scalameta.adt.Main", cp, opts, streams.value.log).get
        args.map(outDir / _._2)
      }
    } else Def.task(Seq.empty[File])
  }.taskValue,
).crossJvm(TestedScalaVersions, publishJvmFor(PublishedScalaVersions))
  .crossNative(TestedScalaVersions, publishNativeFor(PublishedScalaVersions))
  .crossJs(TestedScalaVersions, parsersJsSettings).dependsOn(trees)

def mergedModule(
    projects: File => List[File] = _ => Nil,
    projects2: File => List[File] = _ => Nil,
    projects3: File => List[File] = _ => Nil,
): List[Setting[?]] = List {
  Compile / unmanagedSourceDirectories ++= {
    val base = (ThisBuild / baseDirectory).value
    val scalaBinary = "scala-" + scalaBinaryVersion.value
    val scalaMajor = if (isScala3.value) "scala-3" else "scala-2"
    val allProjects = Iterable
      .concat(projects(base), if (isScala3.value) projects3(base) else projects2(base))
    val res = Seq.newBuilder[File]
    allProjects.foreach { project =>
      res += project / "shared" / "src" / "main" / scalaBinary
      res += project / "shared" / "src" / "main" / scalaMajor
      res += project / "shared" / "src" / "main" / "scala"
      res += project / platformAxis.value.id / "src" / "main" / "scala"
    }
    res.result()
  }
}

lazy val scalameta = projectMatrix.in(file("scalameta/scalameta")).settings(
  moduleName := "scalameta",
  sharedSettings,
  description := "Scalameta umbrella module that includes all public APIs",
  mergedModule(base => List(base / "scalameta" / "contrib")),
).crossAllPublished(TestedScalaVersions, PublishedScalaVersions).dependsOn(parsers)

/* ======================== TESTS ======================== */
lazy val semanticdbIntegration = projectMatrix.in(file("semanticdb/integration")).settings(
  description := "Sources to compile to build SemanticDB for tests.",
  sharedBaseSettings,
  nonPublishableSettings,
  scalacOptions += "-deprecation",
  scalacOptions ++= {
    if (isScala212.value) Nil
    else Seq(
      // "-Xsource:3",
      "-Xsource-features:leading-infix",
    )
  },
  // only Unused.scala pins the warnings of unused definitions
  scalacOptions += {
    val cats = Seq("privates", "locals", "params", "pat-vars").map(c => s"cat=unused-$c")
    val filters = cats.map(_ + "&src=.*/Unused[.]scala:w") ++ cats.map(_ + ":s")
    // scalac 2.12 applies the first matching filter, and 2.13 the last
    (if (isScala213.value) filters.reverse else filters).mkString("-Wconf:", ",", "")
  },
  scalacOptions ++= Seq(
    "-Xplugin-require:semanticdb",
    if (isScala213.value) "-Wunused:imports,privates,locals,patvars,params"
    else "-Ywarn-unused:imports,privates,locals,patvars,params",
    "-Yrangepos",
    "-P:semanticdb:text:on", // include text to print occurrences in expect suite
    "-P:semanticdb:failures:error", // fail fast during development.
    "-P:semanticdb:exclude:Exclude.scala",
    s"-P:semanticdb:sourceroot:${(ThisBuild / baseDirectory).value}",
    "-P:semanticdb:synthetics:on",
  ),
  Compile / javaHome := {
    // force javac to fork by setting javaHome to workaround https://github.com/sbt/zinc/issues/520
    val home = file(sys.props("java.home"))
    val actualHome =
      if (System.getProperty("java.version").startsWith("1.8")) home.getParentFile else home
    Some(actualHome)
  },
  // metacp.expect depends on the classfile version
  javacOptions ++= Seq("-parameters", "--release", "17"),
).crossFullJvm(
  AllScala2Versions,
  v => Seq(scalacOptions += s"-Xplugin:${semanticdbScalacPluginByHash(v).value}"),
).dependsOn(semanticdbIntegrationMacros, semanticdbScalacPlugin)

lazy val semanticdbIntegrationMacros = projectMatrix.in(file("semanticdb/integration-macros"))
  .settings(sharedBaseSettings, nonPublishableSettings, enableMacros, source3Settings)
  .crossFullJvm(AllScala2Versions)

lazy val testkit = projectMatrix.in(file("scalameta/testkit")).settings(
  moduleName := "testkit",
  sharedSettings,
  hasLargeIntegrationTests,
  description := "Testing utilities for scalameta APIs",
).dependsOn(scalameta, io).crossJvm(
  TestedScalaVersions,
  publishJvmFor(PublishedScalaVersions),
  libraryDependencies += "org.rauschig" % "jarchivelib" % "1.2.0",
).crossJs(TestedScalaVersions, publishJsFor(PublishedScalaVersions))
  .crossNative(TestedScalaVersions, publishNativeFor(PublishedScalaVersions))

def testsSettings = Def.settings(
  testSettings,
  scalacOptions ++= {
    if (isScala3.value)
      List("-Wconf:msg=pattern binding uses refutable extractor:s", "-Xcheck-macros")
    else Nil
  },
)

def testsJvmSettings = Def.settings(
  /* munit's pom asks for a scala-library newer than this row's patch, and sbt 2 refuses that. Only
   * this row may pin it: a second pin makes coursier's SameVersion rule reject the graph. */
  dependencyOverrides ++=
    { if (isScala3.value) Nil else Seq("org.scala-lang" % "scala-library" % scalaVersion.value) },
  libraryDependencies ++=
    { if (!isScala3.value) List("org.scala-lang" % "scala-reflect" % scalaVersion.value) else Nil },
  dependencyOverrides += "org.scala-lang.modules" %% "scala-xml" % "2.5.0",
  libraryDependencies += {
    if (isScala3.value) "org.scala-lang" %% "scala3-compiler" % scalaVersion.value % Test
    else "org.scala-lang" % "scala-compiler" % scalaVersion.value % Test
  },
  libraryDependencies ++= {
    if (isScala213.value)
      List("org.scala-lang.modules" %% "scala-parallel-collections" % "1.2.0" % Test)
    else Nil
  },
)

def testsJsSettings = Def.settings( // JS for tests
  scalaJSLinkerConfig ~= { _.withModuleKind(ModuleKind.CommonJSModule) },
)

def testsNativeSettings = Def.settings( // Native for tests
  nativeConfig ~= { _.withMode(scalanative.build.Mode.debug).withLinkStubs(true) },
)

lazy val tests = projectMatrix.in(file("tests")).settings(testsSettings)
  .crossJvm(TestedScalaVersions, testsJvmSettings).crossJs(TestedScalaVersions, testsJsSettings)
  .crossNative(TestedScalaVersions, testsNativeSettings).enablePlugins(BuildInfoPlugin)
  .dependsOn(scalameta, testkit)

/** The classes that the symbol table suites read, built by the rows of this version. */
def symtabInputs(version: String) = Def.setting(Seq[BuildInfoKey](
  "classDirectories" ->
    Seq(common2.publishedClassDir(version).value, common.publishedClassDir(version).value),
  "databaseClasspath" -> semanticdbIntegration.classDir(version).value,
))

def testsSemanticdbSettings(version: String) = Def.settings(
  Test / exportJars := false,
  testSettings,
  // these suites live in tests-semanticdb-symtab, so that a Scala 3 project can compile them too
  Test / unmanagedSourceDirectories +=
    (ThisBuild / baseDirectory).value / "tests-semanticdb-symtab" / "src" / "test" / "scala",
  buildInfoKeys ++= symtabInputs(version).value,
  buildInfoKeys ++= Seq[BuildInfoKey](
    "targetDirectory" -> (Test / target).value.getAbsolutePath,
    "integrationSourceDirectories" -> (semanticdbIntegration.jvmCompile(version) / sourceDirectories)
      .value,
  ),
  dependencyOverrides ++= // project switches to older scala library, so pin these artifacts
    Seq("scala-library", "scala-compiler", "scalap").map("org.scala-lang" % _ % scalaVersion.value),
  /* only this project uses coursier. On a Scala.js row sbt 2's %% asks for the Scala.js build of
   * coursier, which puts a second suffix of fastparse, geny and sourcecode on the classpath. */
  libraryDependencies += ("io.get-coursier" %% "coursier" % "2.1.24").cross(CrossVersion.for3Use2_13),
  Test / fullClasspath := Def.uncached {
    sys.props("sbt.paths.semanticdb-scalac-plugin.compile.jar") =
      semanticdbScalacPluginPackage(version).value
    sys.props("sbt.paths.semanticdb-scalac-core.pom") = fileOf
      .value((semanticdbScalacCore.jvm(version) / makePom).value).getAbsolutePath
    sys.props("sbt.paths.scala-compiler.jars") = scalaInstance.value.allJars
      .mkString(java.io.File.pathSeparator)
    (Test / fullClasspath).value
  },
  /* a forked runMain reads the jars, and the plugin jar bundles classes of semanticdb-shared that
   * call a shaded ScalaPB */
  Test / fullClasspathAsJars := (Test / fullClasspath).value,
  // Needed because some tests rely on the --usejavacp option
  Test / classLoaderLayeringStrategy := ClassLoaderLayeringStrategy.Flat,
)

lazy val testsSemanticdb = projectMatrix.in(file("tests-semanticdb")).dependsOn(
  semanticdbScalacPlugin,
  semanticdbMetac,
  semanticdbMetacp,
  semanticdbMetap,
  semanticdbIntegration,
).crossFullJvm(AllScala2Versions, v => Seq(testsSemanticdbSettings(v)), Seq(scalameta, testkit))
  .enablePlugins(BuildInfoPlugin)

/**
 * The Scala 3 symbol table reads the classes of the latest 2.13 rows. Its output must match the
 * expect files of those rows.
 */
lazy val testsSemanticdbSymtab = projectMatrix.in(file("tests-semanticdb-symtab")).settings(
  testSettings,
  buildInfoKeys ++= symtabInputs(LatestScala213).value,
  Test / resourceDirectory := (testsSemanticdb.jvm(LatestScala213) / Test / resourceDirectory).value,
  Test / fullClasspath := Def.uncached {
    val _ = (semanticdbIntegration.jvmCompile(LatestScala213) / compile).value
    sys.props("sbt.paths.scala-library.jars") =
      (semanticdbIntegration.jvmCompile(LatestScala213) / scalaInstance).value.libraryJars
        .mkString(java.io.File.pathSeparator)
    (Test / fullClasspath).value
  },
).crossJvm(Scala3Rows.map(_._1)).dependsOn(semanticdbSymtab).enablePlugins(BuildInfoPlugin)

lazy val sharedTestSettings = Def.settings(
  sharedSettings,
  nonPublishableSettings,
  testFrameworks := List(TestFrameworks.MUnit),
  libraryDependencies += "org.scalameta" %% "munit" % munit.sbtmunit.BuildInfo.munitVersion,
)

lazy val testSettings = Def.settings(
  sharedTestSettings,
  Test / unmanagedSourceDirectories ++= {
    val base = (Compile / baseDirectory).value
    List(base / "src" / "test" / ("scala-" + scalaVersion.value))
  },
  exposePaths("tests", Test),
  buildInfoKeys := Seq[BuildInfoKey](
    scalaVersion,
    scalaBinaryVersion,
    "latestScala212Version" -> LatestScala212,
    "latestScala213Version" -> LatestScala213,
    "databaseSourcepath" -> (ThisBuild / baseDirectory).value.getAbsolutePath,
    "resourcesDirectory" -> (Test / resourceDirectory).value.getAbsolutePath,
  ),
  buildInfoPackage := "scala.meta.tests",
)

lazy val communitytest = project.in(file("community-test")).settings(
  sharedTestSettings,
  jvmPlatformSettings,
  /* a dependency of the community build drags in a newer scala-library, and SIP-51 wants the
   * compiler no older than that, so this one cannot follow the patch it depends on */
  scalaVersion := LatestScala213,
  crossScalaVersions := Seq(LatestScala213),
).dependsOn(scalameta.jvm(PublishedScala213))

/* ======================== BENCHES ======================== */

def runJmhMain(extraArgs: Def.Initialize[Task[String]] = Def.task("")) = Def.inputTaskDyn {
  val args = any.*.string.parsed // capture the rest of arguments as-is, to pass unchanged
  Def.taskDyn {
    val extra = extraArgs.value
    (Jmh / runMain).toTask(s" org.openjdk.jmh.Main$args$extra")
  }
}

lazy val benchSemanticdb = projectMatrix.in(file("bench/semanticdb")).enablePlugins(BuildInfoPlugin)
  .enablePlugins(JmhPlugin).settings(
    sharedSettings,
    nonPublishableSettings,
    libraryDependencies += "org.scala-lang" % "scala-compiler" % scalaVersion.value,
    buildInfoKeys := Seq[BuildInfoKey]("sourceroot" -> (ThisBuild / baseDirectory).value),
    buildInfoPackage := "scala.meta.internal.bench",
    Jmh / run := runJmhMain(Def.taskDyn {
      // a hoisted .value cannot read a local, so the version reaches the task as a parameter
      def arg(v: String) = Def
        .task(s" -p semanticdbScalacJar=${semanticdbScalacPluginPackage(v).value}")
      arg(getForScalaBinaryVersion(scalaBinaryVersion.value, LatestScala2))
    }).evaluated,
  ).crossJvm(LatestScala2).dependsOn(testsSemanticdb)

lazy val bench = projectMatrix.in(file("bench/scalameta")).enablePlugins(BuildInfoPlugin)
  .enablePlugins(JmhPlugin).settings(
    sharedSettings,
    nonPublishableSettings,
    buildInfoKeys := Seq[BuildInfoKey]("sourceroot" -> (ThisBuild / baseDirectory).value),
    buildInfoPackage := "scala.meta.internal.bench",
    Jmh / resourceDirectory := (Compile / resourceDirectory).value,
    // two Append instances match a bare Classpath, so name the type
    Jmh / fullClasspath ++= { (Compile / fullClasspath).value: Classpath },
    Jmh / run := runJmhMain().evaluated,
  ).crossJvm(PublishedScala2).dependsOn(scalameta)

// ==========================================
// Settings
// ==========================================

lazy val sharedJvmSettings = Def
  .settings(sharedSettings, jvmPlatformSettings, scalaVersion := LatestScala213)

def unusedOptions = Def.setting {
  val generated = "src=.*/src_managed/main/(protobuf|sbt-buildinfo)/.*"
  // scalac 2.12 applies the first matching filter, and 2.13 and 3 the last
  if (isScala213.value) List(
    "-Wunused:imports,privates,locals,patvars,params",
    s"-Wconf:cat=unused&$generated:s",
    // TODO: remove when 2.12 support is removed, as 2.12 needs these imports
    "-Wconf:cat=unused-imports&origin=org[.]scalameta[.]collections[.]Conversions[.].*:s",
  )
  else if (isScala212.value) List(
    // no patvars or params: 2.12 reports quasiquote pattern bindings and the parameters of hooks
    "-Ywarn-unused:imports,privates,locals",
    // 2.12 has no fatal warnings; it also reports the temporaries of named arguments
    s"-Wconf:cat=unused&$generated:s,cat=unused-locals&msg=local val x[$$][0-9]+ :s,cat=unused:e",
  )
  else "-Wunused:imports,privates,locals,params,patvars" ::
    List(generated, "origin=org[.]scalameta[.]collections[.]Conversions[.].*")
      .map(x => s"-Wconf:id=E198&$x:s")
}

lazy val sharedBaseSettings = Def.settings(
  // version is set dynamically by sbt-dynver, but let's adjust it
  version := sys.props.get("scalameta.version").getOrElse {
    val curVersion = version.value
    def dynVer(out: sbtdynver.GitDescribeOutput): String = {
      def tagVersion = out.ref.dropPrefix
      if (out.isCleanAfterTag) tagVersion
      else if (System.getenv("CI") == null) s"$tagVersion-next-SNAPSHOT" // modified for local builds
      else if (out.commitSuffix.distance == 0) tagVersion
      else if (sys.props.contains("backport.release")) tagVersion
      else curVersion
    }
    dynverGitDescribeOutput.value.mkVersion(dynVer, curVersion)
  },
  isSnapshot := version.value.endsWith("-SNAPSHOT"), // overrides dynver setting
  organization := "org.scalameta",
  libraryDependencies ++= {
    if (!isScala212.value) Nil
    else List(compilerPlugin(("org.scalamacros" % "paradise" % "2.1.1").cross(CrossVersion.full)))
  },
  scalacOptions ++= { if (isScala213.value) List("-Ymacro-annotations") else Nil },
  scalacOptions ++= Seq("-feature", "-unchecked"),
  Compile / doc / scalacOptions ++=
    { if (!isScala3.value) Seq("-implicits", "-implicits-hide:.", "-groups") else Seq("-groups") },
  Test / parallelExecution := false, // hello, reflection sync!!
  logBuffered := false,
  ThisBuild / watchTriggeredMessage := Watch.clearScreenOnTrigger,
  evictionErrorLevel := sbt.util.Level.Warn,
  incOptions := Def.uncached(incOptions.value.withLogRecompileOnMacro(false)),
)

lazy val sharedSettings = Def.settings(
  sharedBaseSettings,
  scalacOptions ++= { if (isScala212.value) Nil else List("-Xfatal-warnings") },
  scalacOptions ++= { if (isScala212.value) List("-language:higherKinds") else Nil },
  scalacOptions ++= { if (isScala213.value) List("-Wconf:cat=deprecation:is") else Nil },
  source3Settings,
  scalacOptions ++= {
    val loader = scalaInstance.value.loader
    val noInline = // scalac runs in sbt's JVM and reads that JDK's classes
      try {
        loader.loadClass("scala.tools.asm.Opcodes")
          .getField(s"V${java.lang.Runtime.version.feature}")
        false
      } catch { case _: Throwable => true }
    if (noInline) Nil
    else if (isScala213.value) List("-opt:inline:scala.meta.**", "-Wopt:at-inline-failed")
    else if (isScala212.value) List("-opt:l:inline", "-opt-inline-from:scala.meta.**")
    else Nil
  },
  // test code stands in for a client, which does not inline scalameta
  Test / scalacOptions ~= (_.filterNot(_.startsWith("-opt"))),
  scalacOptions ++= {
    if (isScala3.value) List(
      // Shared 2/3 sources still use `T with Quasi`. That construct is a warning from
      // source 3.4 and a hard error from 3.10, so keep the 3.3 language and silence it.
      "-source:3.3",
      "-Wconf:msg=with as a type operator has been deprecated:silent",
      "-Wconf:msg=.*no longer supported for vararg splices.*:silent",
      "-Wconf:msg=.*Implicit parameters should be provided.*:silent",
      "-Wconf:msg=.* deprecated.*:silent", // covers several
      "-Wconf:cat=deprecation:silent",
    )
    else Nil
  },
  scalacOptions ++= unusedOptions.value,
)

lazy val source3Settings = Def.settings(scalacOptions ++= {
  if (isScala3.value) Nil else List("-Xsource:3")
})

def copyAssemblyJar = Def.task {
  val fatJar = crossTarget.value / (assembly / assemblyJarName).value
  val _ = assembly.value
  fileOf.value.andThen(slimJar => IO.copy(List(fatJar -> slimJar), CopyOptions().withOverwrite(true)))
}

def semanticdbScalacShadedPackage = Def.setting {
  val ver = version.value.replaceAll("[^0-9A-Za-z]", "_")
  s"scala.meta.internal.semanticdb.scalac.shaded_v$ver"
}

def jarClasses(jar: File): List[String] = scala.util.Using
  .resource(new java.util.zip.ZipFile(jar)) { zip =>
    val res = List.newBuilder[String]
    val iter = zip.entries
    while (iter.hasMoreElements) {
      val elem = iter.nextElement().getName
      val stripped = elem.stripSuffix(".class")
      if (elem ne stripped) res += stripped.replace('/', '.')
    }
    res.result()
  }

def packageOf(cls: String): String = cls.substring(0, cls.lastIndexOf('.').max(0))

lazy val mergeSettings = Def.settings(
  sharedSettings,
  // sbt-assembly's shade rules fail on an exported jar
  exportJars := false,
  assembly / test := TestResult.Passed,
  assembly / logLevel := Level.Error,
  assembly / assemblyJarName :=
    name.value + "_" + scalaVersion.value + "-" + version.value + "-assembly.jar",
  assembly / assemblyOption ~= { _.withIncludeScala(false) },
  // scalac loads the plugin under a classloader that has the compiler and its dependencies
  assembly / assemblyExcludedJars := {
    val compilerJars = scalaInstance.value.allJars.map(_.getName).toSet
    (assembly / fullClasspath).value.filter(x => compilerJars.contains(x.data.name))
  },
  // Relocate the plugin's internal implementation classes into a per-version
  // package, so two different semanticdb-scalac versions can coexist on one
  // -Xplugin classpath (e.g. scalafix's vs. sbt's) without their identically
  // named internal classes colliding at link time (see #4640). Only the entry
  // point named in scalac-plugin.xml stays put; shade rules still rewrite its
  // references (and InteractiveSemanticdb's) to the relocated classes.
  assembly / assemblyShadeRules := {
    val pkg = "scala.meta.internal.semanticdb.scalac"
    val shaded = semanticdbScalacShadedPackage.value
    Seq(
      ShadeRule.rename(
        s"$pkg.SemanticdbPlugin" -> s"$pkg.SemanticdbPlugin",
        s"$pkg.SemanticdbPlugin$$" -> s"$pkg.SemanticdbPlugin$$",
        // Prevent double-shading: if classes are already in the shaded package, keep them as-is.
        s"$shaded.**" -> s"$shaded.@1",
        s"$pkg.**" -> s"$shaded.@1",
      ).inAll,
    )
  },
  /* Relocate the libraries that the jar bundles: its pom lists none of them, so a build tool
   * cannot evict them from a runtime classpath (#4080). Move a class one by one if the compiler
   * jars have its package. */
  assembly / assemblyOption := {
    val options = (assembly / assemblyOption).value
    val shaded = semanticdbScalacShadedPackage.value
    val toFile = fileOf.value
    val compilerPackages = scalaInstance.value.allJars.toSet.flatMap(jarClasses).map(packageOf)
    val excludedJars = options.excludedJars.map(_.data).toSet
    val own = organization.value
    val rules = (assembly / externalDependencyClasspath).value.flatMap { cp =>
      val data = cp.data
      // a backport bundles the released artifacts of this build, which keep their names
      def isOwn = cp.get(moduleIDStr)
        .exists(Classpaths.moduleIdJsonKeyFormat.read(_).organization == own)
      if (excludedJars.contains(data) || isOwn) Nil else jarClasses(toFile(data))
    }.groupBy(packageOf).toList.flatMap { case (pkg, classes) =>
      if (pkg.isEmpty || compilerPackages.contains(pkg)) classes.distinct
        .map(x => x -> s"$shaded.$x")
      else List(s"$pkg.*" -> s"$shaded.$pkg.@1")
    }
    options.withShadeRules(options.shadeRules :+ ShadeRule.rename(rules.sorted *).inAll)
  },
  Compile / Keys.`package` := Def.uncached {
    val slimJar = (Compile / Keys.`package`).value
    copyAssemblyJar.value(slimJar)
    slimJar
  },
  Compile / packageBin / packagedArtifact := Def.uncached {
    val (art, slimJar) = (Compile / packageBin / packagedArtifact).value
    copyAssemblyJar.value(slimJar)
    (art, slimJar)
  },
  assembly / assemblyMergeStrategy := {
    case PathList("com", "sun", _*) => MergeStrategy.discard
    case PathList("sun", _*) => MergeStrategy.discard
    case x =>
      val oldStrategy = (assembly / assemblyMergeStrategy).value
      oldStrategy(x)
  },
  mimaCurrentClassfiles := fileOf.value((Compile / Keys.`package`).value),
)

lazy val protobufSettings = Def.settings(
  // sbt 2 puts managed sources in the sources jar already, and adding them duplicates the entries
  Compile / PB.targets := Seq(
    scalapbTarget(scalapbVersion, Def.setting((Compile / sourceManaged).value / "protobuf")).value,
  ),
  Compile / PB.protoSources := Seq(SemanticdbProtoDir),
  PB.additionalDependencies := Nil,
  libraryDependencies ++= {
    val pbruntime = "com.thesamet.scalapb" %% "scalapb-runtime" % scalapbVersion.value
    Seq(pbruntime, pbruntime % "protobuf")
  },
)

def compatibilityPolicyViolation(ticket: String) = Seq(mimaPreviousArtifacts := Set.empty)

lazy val fullCrossVersionSettings = Seq(
  crossVersion := CrossVersion.full,
  Compile / unmanagedSourceDirectories += {
    // NOTE: sbt 0.13.8 provides cross-version support for Scala sources
    // (http://www.scala-sbt.org/0.13/docs/sbt-0.13-Tech-Previews.html#Cross-version+support+for+Scala+sources).
    // Unfortunately, it only includes directories like "scala_2.13", not "scala_2.13.18" that we need.
    // That's why we have to work around here.
    val base = (Compile / sourceDirectory).value
    val versionDir = scalaVersion.value.replaceAll("-.*", "")
    base / ("scala-" + versionDir)
  },
)

lazy val hasLargeIntegrationTests =
  Seq(Test / run / fork := true, Test / run / javaOptions += "-Xss4m")

def exposePaths(projectName: String, config: Configuration) = Def.settings {
  val uncapitalizedName = {
    val chars = config.name.toCharArray
    if (chars.isEmpty) ""
    else {
      chars(0) = chars(0).toLower
      new String(chars)
    }
  }
  val prefix = Seq("sbt", "paths", projectName, uncapitalizedName).mkString("", ".", ".")
  // The tests run in the build's JVM, so a system property reaches them
  def setProp[A](label: String, value: A)(f: A => String): A = {
    System.setProperty(prefix + label, f(value))
    value
  }
  config / fullClasspath := Def.uncached {
    setProp("sources", (config / sourceDirectory).value)(_.getAbsolutePath)
    setProp("resources", (config / resourceDirectory).value)(_.getAbsolutePath)
    // resolvedScalacOptions expands ${CSR_CACHE} and the other roots to real paths
    setProp("options", (config / resolvedScalacOptions).value)(_.mkString(" "))
    val toFile = fileOf.value
    setProp("classes", (config / fullClasspath).value)(
      _.map(x => toFile(x.data).getAbsolutePath).mkString(java.io.File.pathSeparator),
    )
  }
}

lazy val enableMacros = macroDependencies(hardcore = false)

lazy val enableHardcoreMacros = macroDependencies(hardcore = true)

def macroDependencies(hardcore: Boolean) = libraryDependencies ++= {
  if (isScala3.value) Nil
  else {
    val scalaReflect = "org.scala-lang" % "scala-reflect" % scalaVersion.value % "provided"
    val scalaCompiler =
      if (hardcore) List("org.scala-lang" % "scala-compiler" % scalaVersion.value % "provided")
      else Nil
    scalaReflect :: scalaCompiler
  }
}

lazy val docs = project.in(file("scalameta-docs")).settings(
  sharedJvmSettings,
  crossScalaVersions := List(LatestScala213),
  scalaVersion := LatestScala213,
  nonPublishableSettings,
  buildInfoKeys := Seq[BuildInfoKey]("scalameta" -> scalameta),
  buildInfoPackage := "docs",
  moduleName := "scalameta-docs",
  mdocExtraArguments := List("--no-link-hygiene"),
  mdocVariables := Map(
    "VERSION" -> version.value.replaceFirst("\\+.*", ""),
    "SCALA_BINARY_VERSION" -> scalaBinaryVersion.value,
    "SCALA_VERSION" -> scalaVersion.value,
  ),
  mdocOut := (ThisBuild / baseDirectory).value / "website" / "target" / "docs",
  mimaPreviousArtifacts := Set.empty,
).enablePlugins(BuildInfoPlugin, DocusaurusPlugin)
  /* mdoc drags in a released scalameta, so without this the examples compile
   * against that release instead of the tree they document */
  .dependsOn(scalameta.jvm(PublishedScala213))

def fileOf = Def.task(fileConverter.value.toPath(_: xsbti.HashedVirtualFileRef).toFile)

/** The publish tasks of the rows that publish one artifact per full Scala version. */
def semanticdbRows(state: State)(version: String) = {
  val extracted = Project.extract(state)
  extracted.structure.allProjectRefs.filter(ref =>
    extracted.getOpt(ref / crossVersion).contains(CrossVersion.full) &&
      extracted.getOpt(ref / scalaVersion).contains(version),
  ).map(_.project + "/publishSigned")
}

def semanticdbScalacPluginPackage(version: String) = Def.task(
  fileOf.value((semanticdbScalacPlugin.jvmCompile(version) / Keys.`package`).value).getAbsolutePath,
)

// a copy named by its hash, so that a change to the plugin changes the scalac options
def semanticdbScalacPluginByHash(version: String) = Def.task {
  val jar = file(semanticdbScalacPluginPackage(version).value)
  val copy = target.value / "semanticdb-scalac" / s"${Hash.toHex(Hash(jar))}.jar"
  if (!copy.exists) IO.copyFile(jar, copy)
  copy.getAbsolutePath
}
