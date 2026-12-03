package ammonite.runtime

import ammonite.directives.{DirectiveValue, UsingDirective}
import ammonite.interp.Interpreter
import ammonite.util.Name
import ammonite.util.Util.CodeSource
import coursierapi.RepositoryParser

import scala.util.control.NonFatal

/**
 * Handles a kind of using directive (`//> using key value1 value2 …`), like
 * [[ImportHook]] handles a kind of magic import
 *
 * Directives are only read from the beginning of commands and scripts, before any code
 * (they can only be preceded by other directives, comments, and blank lines).
 */
trait DirectiveHook {

  /** Handles a parsed directive that this directive hook was registered for */
  def handle(
      source: CodeSource,
      directive: UsingDirective,
      interp: ImportHook.InterpreterInterface,
      wrapperPath: Seq[Name]
  ): Either[String, Seq[ImportHook.Result]]

  /**
   * Completes a value of a directive handled by this hook
   *
   * @param directory directory relative paths in values are relative to
   * @param prefix value being typed, up to the cursor
   * @return the index in `prefix` where completions start, and the completions
   */
  def complete(
      interp: Interpreter,
      directory: os.Path,
      prefix: String
  ): (Int, Seq[String]) =
    (0, Nil)
}

object DirectiveHook {

  /**
   * Finds the hook of a directive key, among hooks registered by key
   *
   * Besides exact keys, hooks can be registered for a key prefix, like `spark.*`: these handle
   * the directives whose key starts with that prefix and a dot (like `//> using spark.version
   * 3.5.8`), unless a hook is registered for their exact key, or for a longer prefix of it.
   */
  def find(hooks: Map[String, DirectiveHook], key: String): Option[DirectiveHook] =
    // a directive key like `spark.*` is not a prefix, and only matches a hook registered for
    // it as is
    if (isPrefix(key)) None
    else
      hooks.get(key).orElse {
        val parts = key.split("\\.", -1)
        (parts.length - 1 to 1 by -1)
          .map(n => hooks.get(parts.take(n).mkString(".") + ".*"))
          .collectFirst { case Some(hook) => hook }
      }

  /** Whether a key is a key prefix, like `spark.*` (see [[find]]) */
  def isPrefix(key: String): Boolean =
    key.endsWith(".*")

  /** The values of a directive, like the dependencies of `//> using dep a b` */
  def values(directive: UsingDirective): Either[String, Seq[String]] = {
    val values0 = directive.values.filter {
      case _: DirectiveValue.EmptyVal => false
      case _ => true
    }
    if (values0.isEmpty) Left(s"Expected a value after '//> using ${directive.key}'")
    else Right(values0.map(_.stringValue))
  }

  object Dependencies extends DirectiveHook {
    def handle(
        source: CodeSource,
        directive: UsingDirective,
        interp: ImportHook.InterpreterInterface,
        wrapperPath: Seq[Name]
    ): Either[String, Seq[ImportHook.Result]] =
      for {
        signatures <- values(directive)
        depsResolved <- ImportHook.Ivy.resolve(interp, signatures, "dependencies")
        (deps, files) = depsResolved
      } yield Seq(ImportHook.Result.ClassPath(Some(deps), files.map(os.Path(_)), plugin = false))

    override def complete(
        interp: Interpreter,
        directory: os.Path,
        prefix: String
    ): (Int, Seq[String]) =
      if (prefix.isEmpty) (0, Nil)
      else {
        val (from, completions) = interp.dependencyComplete(prefix)
        (from, sortCompletions(prefix.take(from), completions))
      }

    /**
     * Whether a dependency being typed is at its version, like `org.typelevel::cats-core:` or
     * `org.typelevel:cats-core_2.13:2.1`, rather than at its organization or module name
     */
    def isVersion(dependencyPrefix: String): Boolean = {
      val idx = dependencyPrefix.lastIndexOf(':')
      idx >= 0 && {
        // the module name is the last non-empty part before the last ':', the parts in between
        // being empty in 'org::name:' (Scala module) or 'org:::name:' (full cross-version one)
        val parts = dependencyPrefix.substring(0, idx).split(":", -1)
        parts.length >= 2 && parts.last.nonEmpty
      }
    }

    /**
     * Sorts dependency completions, and removes duplicates from them
     *
     * Versions are sorted semantically, highest first, with the coursier version ordering
     * (the one used to pick versions when resolving dependencies). Organizations and module
     * names are left as is (in the order of the repository listings, sorted alphabetically
     * for Maven Central).
     */
    def sortCompletions(dependencyPrefix: String, completions: Seq[String]): Seq[String] = {
      // several repositories may list the same organizations, module names, or versions
      val completions0 = completions.distinct
      if (isVersion(dependencyPrefix))
        completions0.sortWith((a, b) => coursierapi.Version.compare(a, b) > 0)
      else
        completions0
    }
  }

  /**
   * Repositories, like `//> using repository jitpack` or
   * `//> using repository https://repo.example.com/maven2`
   *
   * Accepts the repositories coursier accepts (`central`, `jitpack`, `sonatype:snapshots`,
   * `m2Local`, `ivy2Local`, `ivy:…` patterns, URLs of Maven repositories…).
   */
  object Repositories extends DirectiveHook {
    def handle(
        source: CodeSource,
        directive: UsingDirective,
        interp: ImportHook.InterpreterInterface,
        wrapperPath: Seq[Name]
    ): Either[String, Seq[ImportHook.Result]] =
      values(directive).flatMap { inputs =>
        val results = inputs.map { input =>
          try Right(ImportHook.Result.Repo(RepositoryParser.repository(input)))
          catch {
            // RepositoryParsingError is the declared error, but malformed URLs actually
            // end up as IllegalArgumentException-s
            case e @ (_: coursierapi.error.RepositoryParsingError |
                _: IllegalArgumentException) =>
              Left(s"Error parsing repository '$input': ${e.getMessage}")
          }
        }
        results.collectFirst { case Left(err) => err }.toLeft(results.collect {
          case Right(r) => r
        })
      }
  }

  /**
   * Compiler options, like `//> using option -deprecation` or `//> using options -Xasync`
   *
   * Options are checked first, so that invalid ones are reported right away. Like the
   * compiler, unknown options get a warning in Scala 3, and are ignored.
   */
  object ScalacOptions extends DirectiveHook {
    def handle(
        source: CodeSource,
        directive: UsingDirective,
        interp: ImportHook.InterpreterInterface,
        wrapperPath: Seq[Name]
    ): Either[String, Seq[ImportHook.Result]] =
      for {
        options <- values(directive)
        checked <- interp.checkScalacOptions(options)
        (validOptions, warnings) = checked
      } yield warnings.map(ImportHook.Result.Warning(_)) ++
        Seq(ImportHook.Result.ScalacOptions(validOptions)).filter(_.options.nonEmpty)
  }

  /**
   * Scripts, like `//> using script path/to/script.sc`, loaded like `import $file` does
   *
   * Paths are relative to the directory of the script holding the directive (or to the
   * working directory, for REPL commands). Besides `.sc` files, scripts can be any file with
   * a script reader (see [[ImportHook.InterpreterInterface.scriptReaders]]). Their extension
   * can be omitted. The wrapper object of each script is brought in scope, under the name of
   * the script file without its extension (`script` for `script.sc`).
   */
  object Scripts extends DirectiveHook {
    def handle(
        source: CodeSource,
        directive: UsingDirective,
        interp: ImportHook.InterpreterInterface,
        wrapperPath: Seq[Name]
    ): Either[String, Seq[ImportHook.Result]] =
      source.path.map(os.Path(_)) match {
        case None => Left("Cannot load scripts from code without source")
        case Some(currentScriptPath) =>
          values(directive).flatMap { inputs =>
            val extensions = ImportHook.scriptExtensions(interp)
            val maybeFiles = inputs.map { input =>
              val lastSegment = input.split("[/\\\\]", -1).last
              if (lastSegment.isEmpty || lastSegment == "." || lastSegment == "..")
                Left(s"Malformed script path '$input': expected a path to a script")
              else if (extensions.contains(lastSegment))
                Left(s"Malformed script path '$input': empty script name")
              else
                try {
                  val path = os.Path(input, currentScriptPath / os.up)
                  Right(
                    if (ScriptReader.find(interp.scriptReaders, path).nonEmpty) path
                    else {
                      val candidates = extensions.map(ext => path / os.up / (path.last + ext))
                      candidates.find(os.isFile(_)).getOrElse(candidates.head)
                    }
                  )
                } catch {
                  case NonFatal(e) => Left(s"Malformed script path '$input': ${e.getMessage}")
                }
            }
            maybeFiles.collectFirst { case Left(err) => err } match {
              case Some(err) => Left(err)
              case None =>
                val files = maybeFiles.collect { case Right(f) => f }
                files.foreach(interp.watch)
                val missing = files.filter(!os.isFile(_))
                if (missing.nonEmpty)
                  Left(
                    (if (missing.length == 1) "Script not found: " else "Scripts not found: ") +
                      missing.mkString(", ")
                  )
                else
                  try {
                    val results = files.map { file =>
                      val name = ScriptReader.find(interp.scriptReaders, file)
                        .fold(file.last)(ext => file.last.stripSuffix(ext._1))
                      ImportHook.readScript(interp, file).map { code =>
                        ImportHook.SourceHook.result(
                          source,
                          currentScriptPath,
                          file,
                          name,
                          exec = false,
                          wrapperPath,
                          code
                        )
                      }
                    }
                    results.collectFirst { case Left(err) => err }.toLeft(results.collect {
                      case Right(res) => res
                    })
                  } catch {
                    // like scripts on another drive than the current one on Windows
                    case NonFatal(e) => Left(s"Cannot load scripts: ${e.getMessage}")
                  }
            }
          }
      }

    /** Completes paths of scripts and of the directories that may hold some */
    override def complete(
        interp: Interpreter,
        directory: os.Path,
        prefix: String
    ): (Int, Seq[String]) = {
      val idx =
        if (scala.util.Properties.isWin) math.max(prefix.lastIndexOf('/'), prefix.lastIndexOf('\\'))
        else prefix.lastIndexOf('/')
      val (dirPart, namePrefix) =
        if (idx < 0) ("", prefix)
        else (prefix.substring(0, idx + 1), prefix.substring(idx + 1))
      val dirOpt =
        try Some(if (dirPart.isEmpty) directory else os.Path(dirPart, directory))
        catch { case NonFatal(_) => None }
      val completions = dirOpt.filter(os.isDir(_)).toSeq.flatMap { dir =>
        val entries =
          try os.list(dir)
          catch { case NonFatal(_) => Nil }
        entries
          .filter(_.last.startsWith(namePrefix))
          .filter(p => !p.last.startsWith(".") || namePrefix.startsWith("."))
          .flatMap { p =>
            if (os.isDir(p)) Seq(p.last + "/")
            else if (ScriptReader.find(interp.scriptReaders, p).nonEmpty) Seq(p.last)
            else Nil
          }
          .sorted
      }
      (dirPart.length, completions)
    }
  }

  /** The directive hooks Ammonite uses by default, by directive key */
  val defaults: Map[String, DirectiveHook] = {
    // Scala CLI's names (most directives accept both singular and plural keys)
    val hooks = Seq(
      Seq("dep", "deps", "dependency", "dependencies", "lib", "libs") -> Dependencies,
      Seq("repository", "repositories") -> Repositories,
      Seq(
        "option",
        "options",
        "scalacOption",
        "scalacOptions",
        "scalac-option",
        "scalac-options"
      ) -> ScalacOptions,
      Seq("script", "scripts") -> Scripts
    )
    hooks.flatMap { case (keys, hook) => keys.map(_ -> hook) }.toMap
  }
}
