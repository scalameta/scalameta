package org.scalameta
package build

import sbt.*
import sbt.Keys.*
import sbt.ProjectExtra.given

import scala.scalanative.build.Mode
import scala.scalanative.sbtplugin.ScalaNativeCrossVersion
import scala.scalanative.sbtplugin.ScalaNativePlugin.autoImport.*

import org.scalajs.linker.interface.StandardConfig
import org.scalajs.sbtplugin.ScalaJSCrossVersion
import org.scalajs.sbtplugin.ScalaJSPlugin.autoImport.*

import com.github.sbt.shading.ShadingPlugin
import com.github.sbt.shading.ShadingPlugin.autoImport.*
import com.jsuereth.sbtpgp.PgpKeys
import com.typesafe.tools.mima.plugin.MimaPlugin.autoImport.*

import sbtmatrixsources.ProjectMatrixRows.*

/**
 * Settings a project gets for the platform it builds for, and the combinators that hand them out.
 *
 * These live here rather than in build.sbt because an implicit class declared in build.sbt is not
 * applied to the other statements in build.sbt.
 */
object Extensions {

  import Versions.*

  def isScalaBinaryVersion(version: String) = Def.setting(scalaBinaryVersion.value == version)
  lazy val isScala212 = isScalaBinaryVersion("2.12")
  lazy val isScala213 = isScalaBinaryVersion("2.13")
  lazy val isScala3 = isScalaBinaryVersion("3")

  /**
   * Which row a setting is being evaluated in. Only the source roots of a merged module need to
   * name it; everything else gets its platform's settings handed to it directly.
   */
  val platformAxis = settingKey[Platforms.Platform]("platform this project builds for")

  val commonJsSettings = Def.settings(
    platformAxis := Platforms.JS,
    scalaJSLinkerConfig := StandardConfig().withBatchMode(true),
    scalacOptions ++= {
      if (isSnapshot.value) Seq.empty
      else {
        val localDir = (ThisBuild / baseDirectory).value.toURI.toString
        val githubDir = "https://raw.githubusercontent.com/scalameta/scalameta"
        val prefix = if (isScala3.value) "-scalajs-mapSourceURI" else "-P:scalajs:mapSourceURI"
        Seq(s"$prefix:$localDir->$githubDir/v${version.value}/")
      }
    },
  )

  lazy val nativeSettings = Def.settings(
    platformAxis := Platforms.Native,
    nativeConfig ~= {
      _.withMode(Mode.releaseFast)
      /*
        .withServiceProviders(Map(
          "scala.meta.tokenizers.Tokenize" ->
            Seq("scala.meta.internal.tokenizers.ScalametaTokenizer$AsTokenize$")
        ))
       */
    },
  )

  /** What a JVM row gets whether or not it is cross-built; a JVM-only project takes it by hand. */
  lazy val jvmPlatformSettings = Def.settings(
    platformAxis := Platforms.JVM,
    /* Target Java 8 bytecode for Scala 2 JVM artifacts regardless of the build
     * JDK, so releases built on newer JDKs still run on JDK 8. Scala 3 (3.8+) is
     * built with JDK 17 and needs no -release flag. */
    scalacOptions ++= { if (isScala3.value) Nil else Seq("-release", "8") },
  )

  lazy val adhocRepoUri = sys.props("scalameta.repository.uri")
  lazy val adhocRepoCredentials = sys.props("scalameta.repository.credentials")
  lazy val isCustomRepository = adhocRepoUri != null && adhocRepoCredentials != null

  /** The artifact MiMa compares against: the release this module published before. */
  private def getMimaPreviousArtifacts() = Def.setting {
    if (organization.value == "org.scalameta") {
      val rxVersion = """^(\d+)\.(\d+)\.(\d+)(.+)?$""".r
      val previousVersion = version.value match {
        case rxVersion(major, "0", "0", suffix) if suffix != null =>
          if (suffix.startsWith("-M")) None else Some(s"$major.0.0")
        case rxVersion(major, minor, patch, suffix) if suffix != null =>
          Some(s"$major.$minor.$patch")
        case rxVersion(major, "0", "0", null) => Some(s"$major.0.0")
        case rxVersion(major, minor, "0", null) => Some(s"$major.${minor.toInt - 1}.0")
        case rxVersion(major, minor, patch, null) => Some(s"$major.$minor.0")
        case _ => sys.error(s"Invalid version number: ${version.value}")
      }
      previousVersion.map(v => (organization.value % moduleName.value % v).cross(crossVersion.value))
        .toSet
    } else Set.empty[ModuleID]
  }

  lazy val jvmMimaSettings = Def.settings(mimaPreviousArtifacts := getMimaPreviousArtifacts().value)

  lazy val publishableSettings = Def.settings(
    mimaPreviousArtifacts := Set.empty,
    credentials ++= {
      val credentialsFile =
        if (adhocRepoCredentials != null) new File(adhocRepoCredentials) else null
      if (credentialsFile != null) List(Credentials(credentialsFile)) else Nil
    },
    Compile / publishArtifact := true,
    Test / publishArtifact := false,
    publishMavenStyle := true,
    pomIncludeRepository := { x => false },
    versionScheme := Some("semver-spec"),
    mimaReportSignatureProblems := true,
    mimaBinaryIssueFilters += Mima.languageAgnosticCompatibilityPolicy,
    mimaBinaryIssueFilters += Mima.scalaSpecificCompatibilityPolicy,
    mimaBinaryIssueFilters ++= Mima.apiCompatibilityExceptions,
    licenses += License("BSD", uri("https://github.com/scalameta/scalameta/blob/main/LICENSE.md")),
    pomExtra :=
      <url>https://github.com/scalameta/scalameta</url>
      <inceptionYear>2014</inceptionYear>
      <issueManagement>
        <system>GitHub</system>
        <url>https://github.com/scalameta/scalameta/issues</url>
      </issueManagement>
      <developers>
        <developer>
          <id>xeno-by</id>
          <name>Eugene Burmako</name>
          <url>http://xeno.by</url>
        </developer>
        <developer>
          <id>DavidDudson</id>
          <name>David Dudson</name>
          <url>https://daviddudson.github.io/</url>
        </developer>
        <developer>
          <id>olafurpg</id>
          <name>Ólafur Páll Geirsson</name>
          <url>https://geirsson.com/</url>
        </developer>
        <developer>
          <id>kpbochenek</id>
          <name>Krzysztof Bochenek</name>
          <url>https://github.com/kpbochenek</url>
        </developer>
        <developer>
          <id>mutcianm</id>
          <name>Mikhail Mutcianko</name>
          <url>https://github.com/mutcianm</url>
        </developer>
        <developer>
          <id>maxov</id>
          <name>Max Ovsiankin</name>
          <url>https://github.com/maxov</url>
        </developer>
        <developer>
          <id>gabro</id>
          <name>Gabriele Petronella</name>
          <url>http://buildo.io</url>
        </developer>
        <developer>
          <id>densh</id>
          <name>Denys Shabalin</name>
          <url>http://den.sh</url>
        </developer>
      </developers>,
  )

  lazy val nonPublishableSettings = Seq(
    publish / skip := true,
    mimaPreviousArtifacts := Set.empty,
    // nothing to compare, and the default task would compile the row to find that out
    mimaReportBinaryIssues := {},
    Compile / packageDoc / publishArtifact := false,
    Compile / doc / sources := Seq.empty,
    publishArtifact := false,
    PgpKeys.publishSigned := {},
    publish := {},
  )

  lazy val shadingSettings = Def.settings(
    /* sbt 2 takes the platform from scalaModuleInfo (sbt/sbt#9621), so a CrossVersion that named
     * the platform here would name it twice */
    shadedDependencies ++=
      ShadedDependency.all.map(x => (x.groupID % x.artifactID % "foo").cross(CrossVersion.binary))
        .toSet,
    shadingRules ++=
      ShadedDependency.all.map(x => ShadingRule.moveUnder(x.namespace, "scala.meta.shaded.internal")),
    validNamespaces ++= Set("org", "scala", "java"),
  )

  /* Two rows of one binary version would write the same artifact name, so only the versions this
   * build published before the conversion keep the publishing settings. */
  private def publishFor(platform: Platforms.Platform, versions: Seq[String]): Seq[Setting[?]] =
    if (!Platforms.shouldBuildPlatform(platform)) nonPublishableSettings
    else {
      val keep = Def.setting(versions.contains(scalaVersion.value))
      Def.settings(
        publish / skip := !keep.value,
        publishArtifact := keep.value,
        publishableSettings,
        mimaPreviousArtifacts := {
          if (platform == Platforms.JVM && keep.value) getMimaPreviousArtifacts().value
          else Set.empty
        },
      )
    }

  def publishJvmFor(versions: Seq[String]) = publishFor(Platforms.JVM, versions)
  def publishJsFor(versions: Seq[String]) = publishFor(Platforms.JS, jsScalaVersions(versions))
  def publishNativeFor(versions: Seq[String]) =
    publishFor(Platforms.Native, nativeScalaVersions(versions))

  /** A published JVM row, cross-built or not. */
  lazy val publishJvmSettings =
    if (Platforms.shouldBuildPlatform(Platforms.JVM)) Def
      .settings(publishableSettings, jvmMimaSettings)
    else nonPublishableSettings

  /**
   * Maps the list a JVM row uses to the patch a Scala.js row builds at, see PublishedScala213ForJS.
   * A row cannot rewrite its own axis, so the build maps it at creation.
   */
  def jsScalaVersions(versions: Seq[String]): Seq[String] = versions.flatMap(v =>
    CrossVersion.binaryScalaVersion(v) match {
      case "2.12" => Some(PublishedScala212ForJS)
      case "2.13" => Some(PublishedScala213ForJS)
      case "3" => Some(v)
      case _ => None
    },
  ).distinct

  /** Maps the same list to the patch a Native row builds at. See PublishedScala213ForNative. */
  def nativeScalaVersions(versions: Seq[String]): Seq[String] = versions.map(v =>
    CrossVersion.binaryScalaVersion(v) match {
      case "2.12" => PublishedScala212ForNative
      case "2.13" => PublishedScala213ForNative
      case _ => v
    },
  ).distinct

  /* `bspEnabled := false` leaves a row out of the BSP workspace, so an IDE does not import it.
   * IntelliJ can't load multiple versions, though, so force 2.13 if `ide.scala` is absent. */
  private val ideScala = {
    val prop = sys.props.getOrElse("ide.scala", "").trim
    if (prop.nonEmpty) Some(prop)
    // this looks like IntelliJ
    else if (sys.props.contains("idea.managed"))
      Some(CrossVersion.binaryScalaVersion(PublishedScala213))
    else None
  }

  /* Scala.js and Native hold little code here, and compiling them costs a BSP client its first
   * build, so this build offers the JVM alone until someone asks for more. */
  private val defaultPlatforms = Set(VirtualAxis.jvm.value)

  // an empty set is no filter, so every platform
  private val idePlatforms = sys.props.get("ide.platform")
    .fold(defaultPlatforms)(_.split(',').map(_.trim).filter(_.nonEmpty).toSet)

  // only ever disables a row, so it never overrides another setting
  private def ideSkip(platform: VirtualAxis.PlatformAxis, version: String): Seq[Setting[?]] = {
    val skip = idePlatforms.nonEmpty && !idePlatforms(platform.value) ||
      version.nonEmpty &&
      ideScala.exists(s => s != version && s != CrossVersion.binaryScalaVersion(version))
    if (skip) Seq(bspEnabled := false) else Nil
  }

  implicit class ProjectMatrixExtensions(private val self: ProjectMatrix) extends AnyVal {

    def crossJvm(versions: Seq[String], ss: Def.SettingsDefinition*): ProjectMatrix =
      cross(VirtualAxis.jvm, versions, jvmPlatformSettings, ss)

    /* semanticdb publishes one artifact per full Scala version, so each patch gets a row of its
     * own. The row id carries the patch, because two rows of one binary version would collide. */
    def crossFullJvm(
        versions: Seq[String],
        ss: String => Seq[Def.SettingsDefinition] = _ => Nil,
        deps: Seq[ProjectMatrix] = Nil,
    ): ProjectMatrix = rows(VirtualAxis.jvm, versions)(_.replace('.', '_'))(fullRow(_, ss, deps))

    def crossJs(versions: Seq[String], ss: Def.SettingsDefinition*): ProjectMatrix =
      cross(VirtualAxis.js, jsScalaVersions(versions), commonJsSettings, ss)

    def crossNative(versions: Seq[String], ss: Def.SettingsDefinition*): ProjectMatrix =
      cross(VirtualAxis.native, nativeScalaVersions(versions), nativeSettings, ss)

    /** Every platform, nothing published. */
    def crossAll(versions: Seq[String]): ProjectMatrix = self.crossJvm(versions).crossJs(versions)
      .crossNative(versions)

    /** Every platform, publishing every row it builds. */
    def crossAllPublished(versions: Seq[String]): ProjectMatrix = self
      .crossAllPublished(versions, versions)

    /** Every platform. SCALAMETA_PLATFORM decides which rows publish. */
    def crossAllPublished(versions: Seq[String], publish: Seq[String]): ProjectMatrix = self
      .crossJvm(versions, publishJvmFor(publish)).crossJs(versions, publishJsFor(publish))
      .crossNative(versions, publishNativeFor(publish))

    def shaded: ProjectMatrix =
      if (shadingSettings.isEmpty) self
      else self.enablePlugins(ShadingPlugin).settings(shadingSettings)

    /**
     * Every Scala 3 version gets a row of its own, keyed by an axis, and only Scala3Published
     * publishes.
     */
    private def cross(
        platform: VirtualAxis.PlatformAxis,
        versions: Seq[String],
        platformSettings: Seq[Setting[?]],
        ss: Seq[Def.SettingsDefinition],
    ): ProjectMatrix = rows(platform, versions)(v =>
      Scala3RowIds.getOrElse(v, CrossVersion.binaryScalaVersion(v)),
    ) { v =>
      val unpublished =
        if (!Scala3RowIds.contains(v) || v == Scala3Published) Nil
        else Def.settings(nonPublishableSettings, allowMismatchScala := true)
      _.settings(rowSettings(platform, v, platformSettings, ss) ++ unpublished)
    }

    private def rows(platform: VirtualAxis.PlatformAxis, versions: Seq[String])(
        versionToAxis: String => String,
    )(row: String => Project => Project): ProjectMatrix = {
      val crossAxes = CrossVersionAxes.by(versionToAxis)(versions*)
      self.defaultAxes(VirtualAxis.jvm) // also ignores sbt's hardcoded scala version axis
        .addPlatformsBy(platform)(crossAxes)((_, sv) => row(sv.scalaVersion))
    }

    private def fullRow(
        v: String,
        ss: String => Seq[Def.SettingsDefinition],
        deps: Seq[ProjectMatrix],
    )(p: Project): Project = {
      val pv = getPublishedForScalaVersion(v)
      /* customRow hands each row its own Project, so a row states the dependency for its own
       * version. A module published per binary version has one row a full-cross row can name. */
      val row = p.settings(rowSettings(VirtualAxis.jvm, v, jvmPlatformSettings, ss(v)))
      // a backport of a release must link with its binary artifacts, so it compiles against them
      if (sys.props.contains("backport.release")) row.settings(
        libraryDependencies ++= deps.map(d =>
          Def.setting(organization.value %% (d.jvm(pv) / moduleName).value % version.value),
        ).join.value,
      )
      else row.dependsOn(deps.map(_.jvm(pv))*)
    }

    private def rowSettings(
        axis: VirtualAxis.PlatformAxis,
        version: String,
        platform: Seq[Setting[?]],
        ss: Seq[Def.SettingsDefinition],
    ): Seq[Setting[?]] = platform ++ ideSkip(axis, version) ++ ss.flatMap(_.settings)

    def jvmCompile(v: String) = self.jvm(v) / Compile
    def classDir(v: String) = Def.setting((jvmCompile(v) / classDirectory).value.getAbsolutePath)
    def publishedClassDir(v: String) = classDir(getPublishedForScalaVersion(v))

  }

}
