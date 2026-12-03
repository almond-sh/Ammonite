package ammonite.repl.bsp

import java.io.File
import java.net.URL
import java.nio.file.{Files, Path, Paths}
import java.util.concurrent.ConcurrentHashMap
import java.util.zip.ZipFile

import ammonite.runtime.{Frame, FrameOutputs}
import ch.epfl.scala.bsp4j._

import scala.collection.JavaConverters._
import scala.util.control.NonFatal

/**
 * What a BSP server needs to know about a REPL session
 *
 * Each frame of the session is a build target, depending on the target of its parent frame.
 *
 * @param liveFrames the frames still reachable from the session
 * @param outputs where the sources and byte code of each frame are written, all frames
 *                should be registered there
 * @param scalaVersion the Scala version of the session
 * @param currentScalacOptions the options passed to the compiler, other than class path
 *                             related ones (these can change during the session, like with
 *                             `//> using option`)
 * @param baseClasspath the class path the root frame starts with
 */
final class ReplBspSession(
    liveFrames: () => Seq[Frame],
    val outputs: FrameOutputs,
    val scalaVersion: String,
    currentScalacOptions: () => Seq[String],
    val baseClasspath: Seq[URL]
) {
  import ReplBspSession._

  def frames: Seq[Frame] = liveFrames()

  def scalacOptions: Seq[String] = currentScalacOptions()

  def targetId(frame: Frame): BuildTargetIdentifier =
    new BuildTargetIdentifier(uri(outputs.frameDirectory(frame).toNIO))

  /** The live frames corresponding to `ids`, ignoring unknown ids */
  def framesFor(
      ids: java.util.List[BuildTargetIdentifier]
  ): Seq[(BuildTargetIdentifier, Frame)] = {
    val byId = frames.map(f => targetId(f) -> f).toMap
    ids.asScala.toVector.flatMap(id => byId.get(id).map(id -> _))
  }

  def buildTarget(frame: Frame): BuildTarget = {
    val capabilities = new BuildTargetCapabilities
    // The REPL compiles everything itself, as code gets evaluated: there's nothing to compile
    // upon request (compile requests are no-ops). Clients that compile targets on their own
    // accord (like when files change) and act upon the outcome (like by restarting their
    // presentation compilers) shouldn't do it for these.
    capabilities.setCanCompile(false)
    capabilities.setCanTest(false)
    capabilities.setCanRun(false)
    capabilities.setCanDebug(false)
    val target = new BuildTarget(
      targetId(frame),
      List.empty[String].asJava,
      List("scala").asJava,
      frame.parent.map(targetId).toList.asJava,
      capabilities
    )
    target.setDisplayName(outputs.frameDirectory(frame).last)
    target.setBaseDirectory(uri(outputs.frameDirectory(frame).toNIO))
    target.setDataKind(BuildTargetDataKind.SCALA)
    target.setData(scalaBuildTarget)
    target
  }

  private lazy val scalaBuildTarget: ScalaBuildTarget = {
    val jvmTarget = new JvmBuildTarget
    jvmTarget.setJavaHome(uri(Paths.get(sys.props("java.home"))))
    jvmTarget.setJavaVersion(sys.props("java.version"))
    val target = new ScalaBuildTarget(
      "org.scala-lang",
      scalaVersion,
      scalaBinaryVersion(scalaVersion),
      ScalaPlatform.JVM,
      scalaJars(baseClasspath).asJava
    )
    target.setJvmBuildTarget(jvmTarget)
    target
  }

  /** The class directory of a frame, then the ones of its parents */
  private def classDirectories(frame: Frame): Seq[Path] =
    Iterator.iterate(Option(frame))(_.flatMap(_.parent))
      .takeWhile(_.nonEmpty)
      .flatten
      .map(outputs.classesDirectory(_).toNIO)
      .toVector

  def classpath(frame: Frame): Seq[String] =
    (classDirectories(frame).map(uri) ++
      (frame.classpath ++ baseClasspath).map(urlToUri)).distinct

  def classDirectory(frame: Frame): String =
    uri(outputs.classesDirectory(frame).toNIO)

  def frameScalacOptions(frame: Frame): Seq[String] =
    scalacOptions ++ pluginOptions(frame.pluginClasspath)

  def sources(frame: Frame): Seq[FrameOutputs.Source] =
    outputs.sources(frame)

  def dependencySources(frame: Frame): Seq[String] =
    (frame.classpath ++ baseClasspath)
      .flatMap(sourceJar)
      .distinct
      .map(uri)
}

object ReplBspSession {

  /** URI of a file or directory, without a trailing slash (except for the root directory) */
  def uri(path: Path): String = {
    val path0 = path.toAbsolutePath.normalize
    val uri0 = path0.toUri.toASCIIString
    if (path0.getNameCount == 0) uri0 else uri0.stripSuffix("/")
  }

  /** URI of a class path entry */
  private def urlToUri(url: URL): String =
    filePath(url) match {
      case Some(path) => uri(path)
      case None =>
        try url.toURI.toASCIIString
        catch { case NonFatal(_) => url.toExternalForm }
    }

  /**
   * The path of a `file:` URL
   *
   * Accepts URLs with unescaped characters (like spaces), that `URL.toURI` rejects.
   */
  private def filePath(url: URL): Option[Path] =
    if (url.getProtocol != "file") None
    else
      try Some(Paths.get(url.toURI))
      catch {
        case NonFatal(_) =>
          try Some(new File(url.getPath).toPath)
          catch { case NonFatal(_) => None }
      }

  def scalaBinaryVersion(scalaVersion: String): String =
    if (scalaVersion.startsWith("3.")) "3"
    else scalaVersion.split('.').take(2).mkString(".")

  private def fileName(url: URL): Option[String] =
    if (url.getProtocol == "file") url.getPath.split('/').lastOption
    else None

  private val scalaJarPrefixes = Seq(
    "scala-compiler-",
    "scala-library-",
    "scala-reflect-",
    "scala3-compiler_3-",
    "scala3-library_3-",
    "scala3-interfaces-",
    "tasty-core_3-"
  )

  /** The JARs of the Scala compiler and its dependencies, among `classpath` */
  def scalaJars(classpath: Seq[URL]): Seq[String] =
    classpath
      .filter(url => fileName(url).exists(name => scalaJarPrefixes.exists(name.startsWith)))
      .map(urlToUri)
      .distinct

  /**
   * The source JAR of a JAR, if it's either a source JAR itself, or if a source JAR with the
   * same name is found alongside it (like in the coursier cache, if it fetched it)
   */
  def sourceJar(url: URL): Option[Path] =
    for {
      path <- filePath(url)
      name <- Option(path.getFileName).map(_.toString)
      sourceJar <-
        if (name.endsWith("-sources.jar")) Some(path)
        else if (name.endsWith(".jar"))
          Some(path.resolveSibling(name.stripSuffix(".jar") + "-sources.jar"))
            .filter(Files.isRegularFile(_))
        else None
    } yield sourceJar

  // the descriptors of Scala 2 and Scala 3 compiler plugins
  private val pluginDescriptors = Seq("scalac-plugin.xml", "plugin.properties")

  /**
   * Whether files are compiler plugins, by path and last modification time, so that we don't
   * open all the JARs of the plugin class path each time clients ask for compiler options
   */
  private val compilerPluginCache = new ConcurrentHashMap[(Path, Long), java.lang.Boolean]

  private def isCompilerPlugin(path: Path): Boolean = {
    val lastModified =
      try Files.getLastModifiedTime(path).toMillis
      catch { case NonFatal(_) => -1L }
    compilerPluginCache.computeIfAbsent(
      (path, lastModified),
      _ => java.lang.Boolean.valueOf(isCompilerPlugin0(path))
    ).booleanValue()
  }

  private def isCompilerPlugin0(path: Path): Boolean =
    if (Files.isDirectory(path))
      pluginDescriptors.exists(name => Files.isRegularFile(path.resolve(name)))
    else
      Files.isRegularFile(path) && {
        var zf: ZipFile = null
        try {
          zf = new ZipFile(path.toFile)
          pluginDescriptors.exists(zf.getEntry(_) != null)
        } catch {
          case NonFatal(_) => false
        } finally {
          if (zf != null) zf.close()
        }
      }

  /**
   * Compiler options loading the plugins among `pluginClasspath`
   *
   * Like Ammonite does, we load each plugin along with all the JARs of `pluginClasspath`, that
   * are typically the plugin dependencies.
   */
  def pluginOptions(pluginClasspath: Seq[URL]): Seq[String] = {
    val paths = pluginClasspath
      .flatMap(filePath)
      .distinct
    val (plugins, others) = paths.partition(isCompilerPlugin)
    plugins.map { plugin =>
      "-Xplugin:" + (plugin +: others).map(_.toString).mkString(File.pathSeparator)
    }
  }
}
