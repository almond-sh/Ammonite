package ammonite.runtime

import java.io.{ByteArrayOutputStream, File => JFile}
import java.net.URI

import ammonite.interp.api.IvyConstructor
import ammonite.util.Util.CodeSource
import ammonite.util._
import coursier.cputil.ClassPathUtil
import coursierapi.{Dependency, IvyRepository, MavenRepository, Repository}
import dependency.ScalaParameters
import dependency.api.ops._
import dependency.parser.DependencyParser

import scala.jdk.CollectionConverters._
import scala.util.{Failure, Success, Try}

/**
 * An extensible hook into the Ammonite REPL's import system; allows the end
 * user to hook into `import $foo.bar.{baz, qux => qua}` syntax, and in
 * response load jars or process source files before the "current" compilation
 * unit is run. Can be used to load script files, ivy dependencies, jars, or
 * files from the web.
 */
trait ImportHook {

  /**
   * Handle a parsed import that this import hook was registered to be interested in
   *
   * Note that `source` is optional; not every piece of code has a source. Most *user*
   * code does, e.g. a repl session is based in their CWD, a script has a path, but
   * some things like hardcoded builtin predefs don't
   */
  def handle(
      source: CodeSource,
      tree: ImportTree,
      interp: ImportHook.InterpreterInterface,
      wrapperPath: Seq[Name]
  ): Either[String, Seq[ImportHook.Result]]
}

object ImportHook {

  val defaults = Map[Seq[String], ImportHook](
    Seq("url") -> URL,
    Seq("file") -> File,
    Seq("exec") -> Exec,
    Seq("repo") -> Repo,
    Seq("ivy") -> Ivy,
    Seq("cp") -> Classpath,
    Seq("plugin", "ivy") -> PluginIvy,
    Seq("plugin", "cp") -> PluginClasspath
  )

  /**
   * The minimal interface that is exposed to the import hooks from the
   * Interpreter. Open for extension, if someone needs more stuff, but by
   * default this is what is available.
   */
  trait InterpreterInterface {
    def loadIvy(coordinates: Dependency*): Either[String, Seq[JFile]]
    def watch(p: os.Path): Unit
    def scalaVersion: String

    /**
     * Checks compiler options, before they're passed along
     *
     * @return the errors of the options if some are invalid, or the options to pass to the
     *         compiler along with warnings about the options
     *         (see [[ammonite.compiler.iface.CompilerLifecycleManager.checkScalacOptions]])
     */
    def checkScalacOptions(options: Seq[String]): Either[String, (Seq[String], Seq[String])] =
      Right((options, Nil))

    /**
     * The readers of the scripts that can be loaded, by file extension (see [[ScriptReader]])
     *
     * When a script is referred to without its extension, like with `import $file.foo`, the
     * first extension with an existing file wins.
     */
    def scriptReaders: Seq[(String, ScriptReader)] = ScriptReader.defaults
  }

  /** The extensions of the scripts that can be loaded, by order of preference */
  def scriptExtensions(interp: InterpreterInterface): Seq[String] = {
    val extensions = interp.scriptReaders.map(_._1)
    if (extensions.isEmpty) Seq(ScriptReader.default._1) else extensions
  }

  /** The code of a script, read by the reader registered for its extension */
  def readScript(interp: InterpreterInterface, path: os.Path): Either[String, String] =
    ScriptReader.find(interp.scriptReaders, path)
      .fold[ScriptReader](ScriptReader.Plain)(_._2)
      .read(path)

  /**
   * The result of processing an [[ImportHook]]. Can be either a source-file
   * to evaluate, or additional files/folders/jars to put on the classpath
   */
  sealed trait Result
  object Result {
    case class Source(code: String, codeSource: CodeSource, hookImports: Imports, exec: Boolean)
        extends Result
    case class ClassPath(
        origin: Option[Seq[coursierapi.Dependency]],
        files: Seq[os.Path],
        plugin: Boolean
    ) extends Result
    case class Repo(repo: coursierapi.Repository) extends Result

    /** Options to pass to the compiler, for the code that follows (from `//> using option`) */
    case class ScalacOptions(options: Seq[String]) extends Result

    /**
     * A warning to report to users (like about compiler options that are ignored)
     *
     * Warnings of directive hooks get prefixed with the position of their directive.
     */
    case class Warning(message: String) extends Result
  }

  object File extends SourceHook(false)
  object Exec extends SourceHook(true)

  def resolveFiles(
      tree: ImportTree,
      currentScriptPath: os.Path,
      extensions: Seq[String]
  ): (Seq[(os.RelPath, Option[String])], Seq[os.Path], Seq[os.Path]) = {
    val relative =
      if (tree.prefix.isEmpty) os.rel
      else
        tree.prefix
          .map { case ammonite.util.Util.upPathSegment => os.up; case x => os.rel / x }
          .reduce(_ / _)

    val relativeModules = tree.mappings match {
      case None => Seq(relative -> None)
      case Some(mappings) => for ((k, v) <- mappings) yield relative / k -> v
    }

    def relToFile(relative: os.RelPath) = {
      val base = currentScriptPath / os.up / relative
      extensions.find(ext => os.exists(base / os.up / (relative.last + ext))) match {
        case Some(p) => Right(base / os.up / (relative.last + p): os.Path)
        case None => Left(base)
      }
    }

    val resolved = relativeModules.map(x => relToFile(x._1))
    val missing = resolved.collect { case Left(p) => p }
    val files = resolved.collect { case Right(p) => p }

    (relativeModules, files, missing)
  }
  class SourceHook(exec: Boolean) extends ImportHook {
    // import $file.foo.Bar, to import the file `foo/Bar.sc`
    def handle(
        source: CodeSource,
        tree: ImportTree,
        interp: InterpreterInterface,
        wrapperPath: Seq[Name]
    ) = {

      source.path.map(os.Path(_)) match {
        case None => Left("Cannot resolve $file import in code without source")
        case Some(currentScriptPath) =>
          val extensions = scriptExtensions(interp)
          val (relativeModules, files, missing) = resolveFiles(
            tree,
            currentScriptPath,
            extensions
          )

          files.foreach(interp.watch)
          for (x <- missing; ext <- extensions)
            interp.watch(x / os.up / (x.last + ext))
          if (missing.nonEmpty) {
            Left(
              "Cannot resolve $file import: " +
                missing.map(s => s"$s${extensions.head}").mkString(", ")
            )
          } else {
            val results =
              for (((relativeModule, rename), filePath) <- relativeModules.zip(files))
                yield readScript(interp, filePath).map { code =>
                  SourceHook.result(
                    source,
                    currentScriptPath,
                    filePath,
                    rename.getOrElse(relativeModule.last),
                    exec,
                    wrapperPath,
                    code
                  )
                }
            results.collectFirst { case Left(err) => err }.toLeft(results.collect {
              case Right(res) => res
            })
          }
      }

    }
  }

  object SourceHook {

    /**
     * The script at `filePath`, to be loaded from `source`, and brought in scope as `name`
     *
     * @param currentScriptPath path of `source`, that `filePath` is relative to
     * @param code the code of the script (see [[readScript]])
     */
    def result(
        source: CodeSource,
        currentScriptPath: os.Path,
        filePath: os.Path,
        name: String,
        exec: Boolean,
        wrapperPath: Seq[Name],
        code: String
    ): Result.Source = {

      val (flexiblePkg, wrapper) = Util.pathToPackageWrapper(
        source.flexiblePkgName,
        (filePath relativeTo currentScriptPath / os.up).toNIO
      )

      val fullPrefix = source.pkgRoot ++ flexiblePkg ++ Seq(wrapper) ++ wrapperPath

      val importData = Seq(ImportData(
        fullPrefix.last,
        Name(name),
        fullPrefix.dropRight(1),
        ImportData.TermType
      ))

      val codeSrc = CodeSource(
        wrapper,
        flexiblePkg,
        source.pkgRoot,
        Some(filePath.toNIO)
      )

      Result.Source(
        code,
        codeSrc,
        Imports(importData),
        exec
      )
    }
  }

  object Ivy extends BaseIvy(plugin = false)
  object PluginIvy extends BaseIvy(plugin = true)
  class BaseIvy(plugin: Boolean) extends ImportHook {
    def splitImportTree(tree: ImportTree): Either[String, Seq[String]] = {
      tree match {
        case ImportTree(Seq(part), None, _, _) => Right(Seq(part))
        case ImportTree(Nil, Some(mapping), _, _) if mapping.map(_._2).forall(_.isEmpty) =>
          Right(mapping.map(_._1))
        case _ => Left("Invalid $ivy import " + tree)
      }
    }
    def resolve(
        interp: InterpreterInterface,
        signatures: Seq[String]
    ): Either[String, (Seq[Dependency], Seq[JFile])] =
      resolve(interp, signatures, "$ivy imports")

    /**
     * @param what what the dependencies come from, for error messages
     *             (like "$ivy imports")
     */
    def resolve(
        interp: InterpreterInterface,
        signatures: Seq[String],
        what: String
    ): Either[String, (Seq[Dependency], Seq[JFile])] = {
      val splitted = for (signature <- signatures) yield {
        val (dottyCompat, coords) =
          if (signature.endsWith(" compat")) (true, signature.stripSuffix(" compat"))
          else (false, signature)
        DependencyParser.parse(coords).map { dep =>
          val scalaVersion =
            if (
              (dottyCompat || dep.userParams.exists(_._1 == "compat")) &&
              !interp.scalaVersion.startsWith("2.")
            ) {
              if (scala.util.Properties.versionNumberString.startsWith("2.13."))
                // When dotty compatibility is enabled, pull Scala 2.13 dependencies rather than Scala 3 ones.
                // versionNumberString gives us the right 2.13 version for the current Scala 3 version.
                scala.util.Properties.versionNumberString
              else
                // For Scala 3.8.0 and later versions, scala.util.Properties.versionNumberString
                // isn't the 2.13.x compatible Scala version any more
                "2.13.6"
            } else
              interp.scalaVersion
          val params = ScalaParameters(scalaVersion)
          dep.applyParams(params).toCs
        }
      }
      val errors = splitted.collect { case Left(error) => error }
      val successes = splitted.collect { case Right(v) => v }
      if (errors.nonEmpty)
        Left(s"Invalid $what: " + errors.map(Util.newLine + "  " + _).mkString)
      else
        interp.loadIvy(successes: _*).map((successes, _))
    }

    def handle(
        source: CodeSource,
        tree: ImportTree,
        interp: InterpreterInterface,
        wrapperPath: Seq[Name]
    ): Either[String, Seq[Result.ClassPath]] = for {
      signatures <- splitImportTree(tree)
      depsResolved <- resolve(interp, signatures)
      (deps, resolved) = depsResolved
    } yield Seq(Result.ClassPath(Some(deps), resolved.map(os.Path(_)).toSeq, plugin))
  }
  object Classpath extends BaseClasspath(plugin = false)
  object PluginClasspath extends BaseClasspath(plugin = true)
  class BaseClasspath(plugin: Boolean) extends ImportHook {
    def handle(
        source: CodeSource,
        tree: ImportTree,
        interp: InterpreterInterface,
        wrapperPath: Seq[Name]
    ): Either[String, Seq[Result]] = {
      val singleElemOpt = (tree.prefix, tree.mappings) match {
        // for Scala 2
        case (Seq(elem), None) => Some(elem)
        // for Scala 3
        case (Seq(), Some(Seq((elem, None)))) => Some(elem)
        case _ => None
      }
      singleElemOpt match {
        case Some(elem)
            if elem.contains(JFile.pathSeparator) || elem.contains(
              JFile.separator
            ) || elem.contains("/") || elem.contains("${") =>
          val cwd = source.path.fold(os.pwd)(os.Path(_) / os.up)
          val cp = ClassPathUtil.classPath(elem).map(os.Path(_, cwd))
          Right(Seq(Result.ClassPath(None, cp, plugin)))
        case _ =>
          source.path.map(os.Path(_)) match {
            case None => Left("Cannot resolve $cp import in code without source")
            case Some(currentScriptPath) =>
              val (relativeModules, files, missing) = resolveFiles(
                tree,
                currentScriptPath,
                Seq(".jar", "")
              )

              if (missing.nonEmpty)
                Left("Cannot resolve $cp import: " + missing.mkString(", "))
              else
                Right(Seq(Result.ClassPath(None, files, plugin)))
          }
      }
    }
  }

  object URL extends ImportHook {

    private def resolveURLs(tree: ImportTree): Seq[(URI, String)] = {
      tree.mappings match {
        case Some(mappings) if tree.prefix.isEmpty =>
          mappings.map {
            case (_, None) =>
              throw new IllegalArgumentException("$url import failed")
            case (key, Some(rename)) =>
              val uri = new URI(key)
              if (uri.isAbsolute) {
                (uri, rename)
              } else {
                throw new IllegalArgumentException("$url import failed")
              }
          }
        case _ =>
          throw new IllegalArgumentException("$url import failed")
      }
    }

    override def handle(
        source: CodeSource,
        tree: ImportTree,
        interp: InterpreterInterface,
        wrapperPath: Seq[Name]
    ): Either[String, Seq[Result]] = {
      Try(resolveURLs(tree)) match {
        case Failure(e) =>
          Left(e.getMessage)
        case Success(urlMappings) =>
          Right(urlMappings.map {
            case (uri, rename) =>
              val inputStream = uri.toURL.openStream()
              val code =
                try {
                  val baos = new ByteArrayOutputStream()
                  os.Internals.transfer(inputStream, baos)
                  new String(baos.toByteArray)
                } finally {
                  inputStream.close()
                }

              val codeSrc = CodeSource(
                Name(uri.toString),
                Nil,
                source.pkgRoot,
                None
              )

              val fullPrefix = source.pkgRoot ++ Seq(Name(uri.toString)) ++ wrapperPath
              val importData = Seq(ImportData(
                fullPrefix.last,
                Name(rename),
                fullPrefix.dropRight(1),
                ImportData.TermType
              ))
              Result.Source(
                Util.normalizeNewlines(code),
                codeSrc,
                Imports(importData),
                exec = false
              )
          })
      }
    }
  }

  object Repo extends ImportHook {
    override def handle(
        source: CodeSource,
        tree: ImportTree,
        interp: InterpreterInterface,
        wrapperPath: Seq[Name]
    ) = {
      val urlOpt = (tree.prefix.iterator ++ tree.mappings.iterator.flatMap(_.map(_._1).iterator))
        .take(1)
        .toList
        .headOption
      urlOpt match {
        case Some(url) if url.startsWith("ivy:") =>
          val repo = IvyRepository.of(url.drop(4)) // dropping `ivy:` prefix
          Right(Seq(Result.Repo(repo)))
        case Some(url) =>
          val repo = MavenRepository.of(url)
          Right(Seq(Result.Repo(repo)))
        case None =>
          throw new IllegalArgumentException("$repo import failed")
      }
    }
  }

}
