# Ammonite (Almond fork)

This repository is a fork of [com-lihaoyi/Ammonite](https://github.com/com-lihaoyi/Ammonite), maintained at [almond-sh/Ammonite](https://github.com/almond-sh/Ammonite).

The original Ammonite repository has been deprecated (its original README is preserved in [README.orig.md](README.orig.md)). This fork primarily supports [Almond](https://almond.sh) (the Scala kernel for Jupyter), while keeping the standalone Ammonite REPL and script runner maintained and bringing Almond-motivated features directly into Ammonite so users and libraries can rely on them in both.

## Features

### `//> using` Directives

REPL commands and scripts support Scala CLI / Scala 3 style `//> using` directives at the top of a command or script (before code, alongside comments and shebangs). Directives are parsed by the zero-dependency `ammonite.directives` parser, which `ammonite-repl` ships for every Scala version (it is also published on its own for Scala 3, as `ammonite-directives`), and work identically across Scala 2.12, 2.13, and 3.

```scala
//> using repository jitpack
//> using dep org.typelevel::cats-core:2.12.0
//> using option -deprecation
//> using script ./helpers.sc

import cats.syntax.all._
```

Supported directives:

| Directive | Aliases | What it does |
| --- | --- | --- |
| `//> using dep` | `deps`, `dependency`, `dependencies`, `lib`, `libs` | Resolves and adds Maven/Ivy dependencies via Coursier |
| `//> using repository` | `repositories` | Adds a repository (Maven URLs or Coursier shorthands: `central`, `jitpack`, `sonatype:snapshots`, `m2Local`, `ivy2Local`, `ivy:...`) |
| `//> using option` | `options`, `scalacOption`, `scalacOptions`, `scalac-option`, `scalac-options` | Adds compiler flags (validated before applying) |
| `//> using script` | `scripts` | Loads relative scripts like `import $file` and brings their wrapper objects into scope |
| `//> using jar` | `jars` | Adds local JAR files or class directories to the classpath |
| `//> using resourceDir` | `resourceDirs`, `resource` | Adds resource directories or individual resource files to the classpath |
| `//> using toolkit` | — | Adds a toolkit and its test module (accepts a version, `default`, `latest`, or `<flavor>:<version>`, e.g. `typelevel:default`) |
| `//> using test.*` | `test.dep`, `test.resourceDir`, `test.toolkit` (and plural aliases) | Accepted in the main scope with a warning for compatibility with Scala CLI scripts |

The REPL provides tab completion for directive keys, Maven coordinates (with versions sorted semantically, newest first), and script/JAR/resource paths. Unrecognized directives are reported as errors before any directive in the command is applied.

**Custom directives for embedders:** Implement `ammonite.runtime.DirectiveHook` and pass it via `Interpreter.Parameters.directiveHooks`. Hooks can be registered for an exact key (e.g. `"mykey"`) or a wildcard prefix (e.g. `"spark.*"`) and can provide custom tab completions and emit warnings via `ImportHook.Result.Warning`.

### Interactive Debugger

Ammonite includes an interactive, gdb-like debugger for REPL sessions (requires Java 11+).

Start the REPL with `--debugger`:

```bash
amm --debugger
```

If the JVM was not already launched with a JDWP agent, Ammonite restarts itself with one automatically (keeping the JDWP port closed until the debugger attaches). The `scala-debug-adapter` runtime is loaded on demand in an isolated classloader.

**Setting breakpoints:**

- At the REPL prompt, using colon commands:
  - `:break 4` (or `:b 4`) — line 4 of the latest command
  - `:break cmd3.sc:4` — line 4 of command `cmd3`
  - `:break some.pkg.Foo:12` — line 12 of a class on the classpath
  - `:break /path/to/File.scala:12` — line 12 of a source file
  - `:breakpoints` — list breakpoints
  - `:delete [n]` (or `:d [n]`) — remove breakpoint `n`, or all breakpoints
- Inline in your code by calling `breakpoint()` (automatically imported when `--debugger` is enabled).
- Programmatically through `repl.debugger` (`DebuggerAPI`: `break`, `breakpoints`, `delete`, `clear`, `breakpoint()`).

**Inspecting suspended code:**

When execution hits a breakpoint, the REPL opens a `(debug)` prompt that maps Ammonite wrapper frames back to your original input lines and skips generated wrapper/printer frames while stepping:

- `c` / `continue` (or `Ctrl-D`) — resume execution
- `n` / `next` — step over to the next line
- `s` / `step` — step into method calls
- `finish` — run until the current method returns
- `bt` / `backtrace` — print the stack trace
- `frame [n]`, `up`, `down` — select a stack frame
- `l` / `list [line]` — show source lines around the current location
- `info locals` — show local variables in the selected frame
- `p` / `print <expr>` — evaluate a Scala expression in the selected frame
- `b` / `break [src:]line`, `info breakpoints`, `d` / `delete [n]` — manage breakpoints

Pressing Enter on an empty line repeats the previous debugger command.

### In-REPL BSP Server & SemanticDB

A live REPL session can expose itself over the Build Server Protocol (BSP) so IDEs and language servers (such as Metals or Plasmon) can inspect session code, types, and dependencies.

Start the REPL with a session directory, optional SemanticDB generation, and a BSP Unix domain socket (BSP requires Java 17+):

```bash
amm --session-directory /tmp/amm-session --semanticdb --bsp-socket /tmp/amm.bsp.sock
```

- `--session-directory <dir>` writes the sources and bytecode of each REPL frame (`frame-0`, `frame-1`, ...) into subdirectories of `<dir>`.
- `--semanticdb` generates SemanticDB files for REPL cells inside each frame's class directory (requires `--session-directory`).
- `--bsp-socket <path>` starts an in-process BSP server listening on a Unix domain socket at `<path>` (requires `--session-directory` and Java 17+).

Each session frame is exposed as a BSP build target. The server implements `ScalaScriptBuildServer` (`buildTarget/wrappedSources`), reports `dependencySources`, and notifies connected clients when frames, classpaths, or compiler options change.

### Compiler Options

Compiler flags can be passed as plain text at startup, via directives, or dynamically during a session:

- **Command line** (`-O` / `--scalac-option`, repeatable):
  ```bash
  amm -O -explain -O -deprecation
  ```
- **Directives**:
  ```scala
  //> using option -explain -deprecation
  ```
- **At runtime** (takes effect starting from the next REPL command or script block):
  ```scala
  interp.addScalacOptions("-explain", "-deprecation")
  interp.scalacOptions // inspect currently active user options
  ```

Compiler options are included in script compile cache keys so cached scripts recompile when options change.

### Execute Hooks & Cell Magics

Execute hooks let libraries intercept, rewrite, or directly evaluate REPL commands before the Scala compiler sees them. Together with built-in cell magic parsing, this allows libraries such as `almond-scalapy` to provide IPython-style cell magics (e.g. `%%python`) in both Almond and the standalone Ammonite REPL.

**Registering a hook:**

```scala
interp.addExecuteHook("echo", { code =>
  if (code.startsWith("%%echo\n") || code == "%%echo") {
    println(code.stripPrefix("%%echo").trim)
    None // handled directly; skip compilation and remaining hooks
  } else {
    Some(code) // pass through unchanged (or return rewritten Scala code)
  }
})
```

Hooks are managed by name via `interp.addExecuteHook(name, hook)`, `interp.removeExecuteHook(name)`, and `interp.executeHooks()`, using only standard Scala types (`String => Option[String]`) so libraries can register hooks reflectively without coupling to an Ammonite version.

**Using cell magics in the REPL:**

Commands whose first line starts with `%%<name>` are accepted by the REPL front-end as multi-line blocks terminated by a blank line, and dispatched to registered execute hooks:

```text
@ %%echo
  hello from a cell magic

hello from a cell magic
```

If no execute hook handles a `%%<name>` command, the REPL reports an unknown cell magic error.

### Post-Interrupt Hooks

Post-interrupt hooks run after user code is interrupted (such as pressing `Ctrl-C` in the REPL, or when an embedder calls `Interpreter.runPostInterruptHooks`). They run on a separate thread from user code so integrations like Apache Spark can cancel remote jobs that interrupting the local JVM thread alone does not stop.

```scala
interp.addPostInterruptHook("spark-cancel", () => sparkContext.cancelAllJobs())
```

Manage hooks by name with `interp.addPostInterruptHook(name, hook)`, `interp.removePostInterruptHook(name)`, and `interp.postInterruptHooks()`. Hooks run in registration order and independently of one another (exceptions thrown by one hook are reported without preventing later hooks from running).

On Java 20+, where `Thread.stop` is unsupported, `Ctrl-C` interrupts user code via `Thread.interrupt` and clears the thread's interrupt status afterward.

### Script Loading, Custom File Types & Multi-Block Scripts

Scripts can be loaded with `//> using script`, `import $file`, or `import $exec`.

- **Multi-block scripts**: Scripts split into multiple compilation units with `@` expose definitions from *all* blocks through the script's wrapper object (with later blocks shadowing earlier ones), on both Scala 2 and Scala 3.
- **Custom file types (`ScriptReader`)**: Embedders can register custom readers by file extension in `Interpreter.Parameters.scriptReaders` so non-`.sc` files (such as Jupyter `.ipynb` notebooks) can be loaded through `import $file`, `import $exec`, and `//> using script`, complete with extension-less paths and tab completion:
  ```scala
  val reader: ammonite.runtime.ScriptReader = path => Right(extractScalaCode(path))
  val params = Interpreter.Parameters(
    scriptReaders = ScriptReader.defaults :+ (".ipynb" -> reader)
  )
  ```
- **Script reloading**: Embedders that reload a modified script under a new wrapper name have prior imports updated to point to the reloaded version.

### Scala 3 Support

Ammonite supports Scala 3 LTS (`3.3.9`), `3.9.0`, and `3.10.1` across both the REPL and scripts, including:

- Scala 3 `given` imports (wildcard, `given`, typed-given, renamed, and masked selectors).
- Top-level `scala.language.*` imports (including experimental features such as `captureChecking`, `pureFunctions`, `namedTuples`, and source versions) hoisted and carried across subsequent REPL cells.
- Top-level `export` clauses, `opaque type` definitions, enums, extension methods, anonymous `given` definitions, wildcard `val` bindings, and macros defined in earlier script blocks.
- Compiler-based type rendering using Dotty's `ReplPrinter` (stripping wrapper prefixes and respecting in-scope imports) for accurate display of named tuples, union/intersection types, type aliases, and earlier-cell types, plus clean error locations and stack-trace line numbers.

## Embedding & Published Artifacts

Releases and `main`-branch snapshots are published to Maven Central (and mirrored to GitHub Packages) under organization **`sh.almond.ammonite`**.

Every module is published **once per binary Scala version** (`_2.12`, `_2.13`, `_3`) rather than once per Scala patch release (except `ammonite-debug-adapter`, which is published for `_2.13` only, and `ammonite-directives`, which is published for `_3` only). `ammonite-compiler` bundles patch-version-specific compiler internals and selects the matching implementation at runtime based on the Scala compiler on the classpath.

`ammonite` does not depend transitively on `ammonite-compiler`. When embedding Ammonite, add `sh.almond.ammonite::ammonite` (or `ammonite-repl`), `sh.almond.ammonite::ammonite-compiler`, and the Scala compiler version you want to run.

`Interpreter.processLine` and `evaluateLine` hold the interpreter lock only while compiling and loading wrapper classes and release it before running user code, allowing embedders (such as Almond's Jupyter subshells) to run multiple REPL lines concurrently.

| Artifact | Cross-versions | Description |
| --- | --- | --- |
| `ammonite` | `_2.12`, `_2.13`, `_3` | Main CLI entry point (`ammonite.AmmoniteMain`) and script runner |
| `ammonite-compiler` | `_2.12`, `_2.13`, `_3` | Scala compiler integration, preprocessor, and completer |
| `ammonite-repl` | `_2.12`, `_2.13`, `_3` | REPL, interpreter, runtime, directive hooks, and in-REPL BSP server, along with the interactive terminal front-end (`ammonite.terminal`), the `//> using` directive parser (`ammonite.directives`), and the in-session debugger, DAP client, and JDWP management (`ammonite.debugger`) |
| `ammonite-repl-api` | `_2.12`, `_2.13`, `_3` | Public `InterpAPI`, `ReplAPI`, and `DebuggerAPI` interfaces, along with shared utilities, colors, and model types (`ammonite.util`) |
| `ammonite-directives` | `_3` | The zero-dependency `//> using` directive parser on its own (Java 8 compatible), for tools that don't depend on the rest of Ammonite |
| `ammonite-debug-adapter` | `_2.13` | `scala-debug-adapter` wrapper loaded dynamically in its own classloader |

### Supported Scala & Java Versions

- **Scala 2.12**: `2.12.8`–`2.12.21` (built with `2.12.8`, targets Java 8)
- **Scala 2.13**: `2.13.3`–`2.13.18` (built with `2.13.3`, targets Java 8)
- **Scala 3**: `3.3.9` LTS (targets Java 11), `3.9.0` (targets Java 17), and `3.10.1` (targets Java 17)

### Migrating from `com.lihaoyi` Ammonite

If you are migrating from upstream `com.lihaoyi` Ammonite:

- **Coordinates**: Switch organization to `sh.almond.ammonite` with binary cross-versions (`::` instead of `:::`), and declare `ammonite-compiler` alongside your Scala compiler dependency.
- **`java.nio.file.Path` instead of `os.Path`**: Public APIs (`interp.watch`, `interp.load.cp`, `interp.load.module`, `repl.load.exec`, and `@main` script path parameters) take `java.nio.file.Path`, and `os-lib` is no longer exposed in `--thin` mode or depended on by `ammonite-compiler`.
- **Removed components**: `sshd`, the old Scalatex documentation site (`readme/`), the old standalone script-only BSP server (replaced by the in-REPL BSP server), built-in `grep`/`tail`/`time`/`browse`/`source`/`desugar` tools, typed REPL bindings (`Bind` / `typename`), and `acyclic` have been removed.

## Development

This repository builds with [Mill](https://mill-build.org) (`./mill`). Cross-Scala modules support short version aliases where unambiguous (e.g. `amm[2.13]`, `amm[3]`, `shell[3.10]`):

- **Run the REPL**:
  ```bash
  ./mill -i 'shell[3.10.1].run'
  ./mill -i 'shell[2.13.18].run'
  ```
- **Build a launcher or standalone assembly**:
  ```bash
  ./mill -i 'shell[3.10.1].launcher'
  ./mill -i 'shell[3.10.1].assembly'
  ```
- **Run test suites**:
  ```bash
  ./mill -i 'terminal[2.13].test'
  ./mill -i 'amm.repl[3].test[3.10.1]'
  ./mill -i 'amm[2.13].test[2.13.18]'
  ./mill -i 'integration[3.10.1].__.test'
  ./mill -i 'shell[2.13.18].java8Test'
  ```
- **Compile everything**:
  ```bash
  ./mill -i -k '__.compile'
  ```

For architecture notes, see [internals-docs/](internals-docs/), and for upstream historical documentation, see [README.orig.md](README.orig.md).
