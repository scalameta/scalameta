package scala.meta.metacp

import scala.meta.cli.*
import scala.meta.internal.io.PathIO
import scala.meta.io.*

import scala.annotation.tailrec

final class Settings private (
    val out: AbsolutePath,
    val classpath: Classpath,
    val dependencyClasspath: Classpath,
    val scalaLibrarySynthetics: Boolean,
    val par: Int,
    val verbose: Boolean,
    val usejavacp: Boolean,
    val includeJdk: Boolean,
    val stubBrokenSignatures: Boolean,
    val logBrokenSignatures: Boolean,
    // the classpath entries as passed to `parse` or `withClasspath`
    private[meta] val classpathArgs: List[String],
) {

  private def this() = this(
    out = Settings.defaultOut,
    classpath = Classpath(Nil),
    dependencyClasspath = Classpath(Nil),
    scalaLibrarySynthetics = false,
    par = 0,
    verbose = false,
    usejavacp = false,
    includeJdk = false,
    stubBrokenSignatures = false,
    logBrokenSignatures = false,
    classpathArgs = Nil,
  )

  def withOut(out: AbsolutePath): Settings = copy(out = out)

  private[meta] def withClasspath(classpath: Classpath, args: List[String]): Settings =
    copy(classpath = classpath, classpathArgs = args)
  def withClasspath(classpath: Classpath): Settings =
    withClasspath(classpath, classpath.entries.map(_.toString))
  def withClasspath(args: List[String]): Settings = withClasspath(Classpath.fromPaths(args), args)

  def withDependencyClasspath(classpath: Classpath): Settings = copy(dependencyClasspath = classpath)

  def withScalaLibrarySynthetics(include: Boolean): Settings = copy(scalaLibrarySynthetics = include)

  def withPar(par: Int): Settings = copy(par = par)

  def withVerbose(verbose: Boolean): Settings = copy(verbose = verbose)

  def withUsejavacp(usejavacp: Boolean): Settings = copy(usejavacp = usejavacp, includeJdk = true)

  def withIncludeJdk(includeJdk: Boolean): Settings = copy(includeJdk = includeJdk)

  def withStubBrokenSignatures(stubBrokenSignatures: Boolean): Settings =
    copy(stubBrokenSignatures = stubBrokenSignatures)

  def withLogBrokenSignatures(logBrokenSignatures: Boolean): Settings =
    copy(logBrokenSignatures = logBrokenSignatures)

  private def copy(
      out: AbsolutePath = out,
      classpath: Classpath = classpath,
      dependencyClasspath: Classpath = dependencyClasspath,
      scalaLibrarySynthetics: Boolean = scalaLibrarySynthetics,
      par: Int = par,
      verbose: Boolean = verbose,
      usejavacp: Boolean = usejavacp,
      includeJdk: Boolean = includeJdk,
      stubBrokenSignatures: Boolean = stubBrokenSignatures,
      logBrokenSignatures: Boolean = logBrokenSignatures,
      classpathArgs: List[String] = classpathArgs,
  ): Settings = new Settings(
    out = out,
    classpath = classpath,
    dependencyClasspath = dependencyClasspath,
    scalaLibrarySynthetics = scalaLibrarySynthetics,
    par = par,
    verbose = verbose,
    usejavacp = usejavacp,
    includeJdk = includeJdk,
    stubBrokenSignatures = stubBrokenSignatures,
    logBrokenSignatures = logBrokenSignatures,
    classpathArgs = classpathArgs,
  )

}

object Settings {

  def parse(args: List[String]): Either[String, Settings] = {
    @tailrec
    def loopNoOpts(args: List[String], settings: Settings): Either[String, Settings] = args match {
      case arg :: rest =>
        if (arg == "--") loopNoOpts(rest, settings)
        else if (rest.isEmpty) Right(settings.withClasspath(Classpath.toPaths(arg)))
        else Left(s"unsupported argument ${rest.head}")
      case _ => Right(settings)
    }
    @tailrec
    def loop(args: List[String], settings: Settings): Either[String, Settings] = args match {
      case "--" :: rest => loopNoOpts(rest, settings)
      case "--out" :: arg :: rest => loop(rest, settings.withOut(AbsolutePath(arg)))
      case "--cache-dir" :: _ => Left("--cache-dir is deprecated, use --out instead")
      case "--dependency-classpath" :: arg :: rest =>
        loop(rest, settings.withDependencyClasspath(Classpath(arg)))
      case "--exclude-scala-library-synthetics" :: rest =>
        loop(rest, settings.withScalaLibrarySynthetics(false))
      case "--include-scala-library-synthetics" :: rest =>
        loop(rest, settings.withScalaLibrarySynthetics(true))
      case "--par" :: rest => rest.headOption.flatMap(_.toIntOption) match {
          case Some(par) if par >= 0 => loop(rest.tail, settings.withPar(par))
          case _ => loop(rest, settings.withPar(Int.MaxValue))
        }
      case "--verbose" :: rest => loop(rest, settings.withVerbose(true))
      case "--usejavacp" :: rest => loop(rest, settings.withUsejavacp(true))
      case "--stub-broken-signatures" :: rest => loop(rest, settings.withStubBrokenSignatures(true))
      case "--log-broken-signatures" :: rest => loop(rest, settings.withLogBrokenSignatures(true))
      case arg :: _ if arg.startsWith("-") => Left(s"unsupported flag $arg")
      case _ => loopNoOpts(args, settings)
    }
    loop(args, new Settings())
  }

  def parse(args: List[String], reporter: Reporter): Option[Settings] = parse(args) match {
    case Left(msg) =>
      reporter.err.println(msg)
      None
    case Right(settings) => Some(settings)
  }

  def defaultOut: AbsolutePath = PathIO.workingDirectory.resolve("out")

  def apply(): Settings = new Settings()
}
