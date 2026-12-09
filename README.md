# Ammonite (Almond fork)

This repository is a **fork of [com-lihaoyi/Ammonite](https://github.com/com-lihaoyi/Ammonite)**, maintained at **[almond-sh/Ammonite](https://github.com/almond-sh/Ammonite)**.

The original Ammonite repository has been deprecated and discontinued (see the original README preserved in [README.orig.md](README.orig.md)). This fork exists primarily to support **[Almond](https://almond.sh)** (the Scala kernel for Jupyter), which uses Ammonite as its Scala interpreter and REPL engine, while also keeping the standalone Ammonite REPL and script runner actively maintained and bringing Almond-motivated capabilities directly into Ammonite so libraries and users can rely on them in both Ammonite and Almond.

## Highlights & Features Added Compared to Upstream

### 1. Scala CLI `//> using` Directives
([#54](https://github.com/almond-sh/Ammonite/pull/54), [#55](https://github.com/almond-sh/Ammonite/pull/55), [#65](https://github.com/almond-sh/Ammonite/pull/65))

REPL commands and scripts natively support Scala CLI / Scala 3 style `//> using ...` directives in their preamble (before code, alongside comments and shebangs), backed by a new standalone `ammonite-directives` module ported from Scala 3's `scala3-directives-parser` so it works identically across Scala 2.12, 2.13, and 3:

- **Dependencies**: `//> using dep` (`deps`, `dependency`, `dependencies`, `lib`, `libs`)
- **Repositories**: `//> using repository` (`repositories`) — accepts Coursier repository shorthands (`central`, `jitpack`, `sonatype:snapshots`, `m2Local`, `ivy2Local`, `ivy:...`) and Maven URLs
- **Compiler options**: `//> using option` (`options`, `scalacOption`, `scalacOptions`, `scalac-option`, `scalac-options`), validated upfront
- **Scripts**: `//> using script` (`scripts`) — loads relative scripts like `import $file` and brings their wrappers into scope (including from predefs and `$exec` scripts)
- **Local JARs & class directories**: `//> using jar` (`jars`)
- **Resources**: `//> using resourceDir` (`resourceDirs`, `resource`) — accepts both directories and single files
- **Toolkits**: `//> using toolkit` — supports versions, `default`, `latest`, and `<flavor>:<version>` (e.g., `typelevel:default`), adding both the toolkit and its test module
- **Test-scoped directives**: `test.dep`, `test.resourceDir`, `test.toolkit` (and plural aliases) — accepted in the main scope with a warning for compatibility with Scala CLI scripts
- **Tab completion & diagnostics**: tab completion for directive keys, Maven dependencies (with versions sorted semantically, newest first), and script/JAR/resource paths; unrecognized directives are reported as errors before any directive is applied
- **Extensible `DirectiveHook` API**: embedders can register custom directive hooks by exact key or wildcard key prefix (e.g., `spark.*`), emit warnings via `ImportHook.Result.Warning`, and provide custom value completions

### 2. Interactive Debugger & DAP Support
([#58](https://github.com/almond-sh/Ammonite/pull/58), [#59](https://github.com/almond-sh/Ammonite/pull/59), [#61](https://github.com/almond-sh/Ammonite/pull/61))

Full debugging support for both the standalone REPL and embedded sessions (such as Almond kernels), built on two new modules — `ammonite-debugger` (`SessionDebugger`, DAP client, JDWP management) and `ammonite-debug-adapter` (running `scala-debug-adapter` in an isolated classloader loaded on demand):

- Start the REPL with `--debugger` (requires Java 11+; Ammonite automatically restarts itself with a JDWP agent if needed, using `onjcmd` on Java 11–23 and `onthrow` on Java 24+ so the JDWP port remains closed until a debugger actually attaches)
- Set breakpoints via `:break <location>` / `:b` at the REPL prompt (e.g. `:break 4`, `:break cmd3.sc:4`, `:break some.pkg.Foo:12`, or `/path/to/File.scala:12`), programmatically through `repl.debugger` (`DebuggerAPI`), or directly in code by calling `breakpoint()`
- When execution stops, a gdb-like `(debug)` prompt supports stepping (`continue`/`c`, `next`/`n`, `step`/`s`, `finish`), stack inspection (`bt`/`backtrace`, `frame`/`up`/`down`, `list`/`l`), inspecting locals (`info locals`), evaluating expressions in the selected frame (`p`/`print <expr>`), and managing breakpoints (`break`, `info breakpoints`, `delete`)
- Maps Ammonite wrapper stack frames back to original user input lines, skips generated wrapper/printer frames when stepping, and automatically restarts the debug adapter when session frames or classpaths change

### 3. In-REPL BSP Server & SemanticDB Support
([#25](https://github.com/almond-sh/Ammonite/pull/25), [#56](https://github.com/almond-sh/Ammonite/pull/56), [#61](https://github.com/almond-sh/Ammonite/pull/61))

Live REPL sessions can be exposed to IDEs and language servers (such as Metals or Plasmon) via the Build Server Protocol:

- `--session-directory <dir>`: writes the sources and bytecode of each REPL frame (`frame-0`, `frame-1`, …) to disk
- `--semanticdb`: generates SemanticDB files for REPL cells inside each frame's class directory (requires `--session-directory`)
- `--bsp-socket <path>`: starts an in-process BSP server listening on a Unix domain socket (requires `--session-directory` and Java 17+), exposing each session frame as a build target
- Implements `ScalaScriptBuildServer` (`buildTarget/wrappedSources`, matching Scala CLI's script BSP extension), dynamically reflects updated `scalacOptions` and classpaths, and reports `dependencySources`

### 4. Execute Hooks & Cell Magic Commands
([#68](https://github.com/almond-sh/Ammonite/pull/68))

- Named execute hooks on `InterpAPI`: `interp.addExecuteHook(name, hook)`, `interp.removeExecuteHook(name)`, and `interp.executeHooks()` — mirroring Almond's execute hooks
- Hooks inspect each REPL command before compilation and return unchanged code, rewritten Scala code, or `None` if the hook executed the command itself; the API uses only standard Scala types so libraries can register hooks via reflection without coupling to a specific Ammonite version
- REPL front-ends now accept IPython-style **cell magics** (commands whose first line starts with `%%<name>`, such as `%%python`, ending with a blank line) and hand them to registered execute hooks — allowing libraries like `almond-scalapy` to provide `%%python` cells in the Ammonite REPL as well as in Almond

### 5. Post-Interrupt Hooks & Java 20+ Ctrl-C Support
([#64](https://github.com/almond-sh/Ammonite/pull/64), [#66](https://github.com/almond-sh/Ammonite/pull/66))

- Named post-interrupt hooks on `InterpAPI`: `interp.addPostInterruptHook(name, hook: () => Unit)`, `interp.removePostInterruptHook(name)`, and `interp.postInterruptHooks()` — mirroring Almond's `kernel.addPostInterruptHook`
- Hooks run independently after user code is interrupted (on Ctrl-C in the REPL, or via `Interpreter.runPostInterruptHooks` in embedders like Almond) so integrations (e.g. Apache Spark) can cancel external jobs that stopping the local thread alone does not cancel
- On Java 20+ (where `Thread.stop` throws `UnsupportedOperationException`), Ctrl-C falls back to `Thread.interrupt` and clears the main thread's interrupt flag after each command

### 6. Concurrent REPL Line Execution
([#67](https://github.com/almond-sh/Ammonite/pull/67))

- `Interpreter.processLine` and `evaluateLine` now hold the interpreter lock only while compiling and loading wrapper classes, releasing it before executing user code (split into `Evaluator.loadClass` + `Evaluator.runLine`)
- Uses thread-local tracking of used earlier definitions and thread-safe frame/classloader updates so multiple lines can execute concurrently — enabling Jupyter kernel subshells (JEP 91) in Almond

### 7. Script Loading, Custom File Types & Reloading
([#62](https://github.com/almond-sh/Ammonite/pull/62))

- **`ScriptReader` API** (`Interpreter.Parameters.scriptReaders`): lets embedders register custom readers by file extension alongside `.sc` (e.g. Jupyter `.ipynb` notebooks in Almond) for `import $file`, `import $exec`, and `//> using script`, including extension-less paths and path completion
- **Full multi-block script exports**: scripts split into multiple blocks with `@` now expose definitions from *all* blocks through the script's wrapper name (via `export` clauses on Scala 3 and compiler-plugin-generated forwarders on Scala 2), with later blocks shadowing earlier ones
- **Script reloading**: when an embedder reloads a changed script under a new wrapper name, prior imports from that script are updated to point to the new version, and class-based wrapper fields no longer shadow re-imported scripts

### 8. Compiler Options as Text
([#49](https://github.com/almond-sh/Ammonite/pull/49))

- Pass compiler flags directly on the command line with `-O` / `--scalac-option` (repeatable, e.g. `amm -O -explain`)
- Add options at runtime from the REPL, predefs, or scripts via `interp.addScalacOptions(...)` (and inspect them via `interp.scalacOptions`), taking effect from the next command or script block and reflected in script compile cache keys

### 9. Extensive Scala 3 Support & Polish
([#27](https://github.com/almond-sh/Ammonite/pull/27), [#33](https://github.com/almond-sh/Ammonite/pull/33), [#34](https://github.com/almond-sh/Ammonite/pull/34), [#35](https://github.com/almond-sh/Ammonite/pull/35), [#36](https://github.com/almond-sh/Ammonite/pull/36), [#37](https://github.com/almond-sh/Ammonite/pull/37), [#38](https://github.com/almond-sh/Ammonite/pull/38), [#40](https://github.com/almond-sh/Ammonite/pull/40), [#41](https://github.com/almond-sh/Ammonite/pull/41), [#42](https://github.com/almond-sh/Ammonite/pull/42), [#44](https://github.com/almond-sh/Ammonite/pull/44), [#45](https://github.com/almond-sh/Ammonite/pull/45), [#46](https://github.com/almond-sh/Ammonite/pull/46), [#47](https://github.com/almond-sh/Ammonite/pull/47), [#49](https://github.com/almond-sh/Ammonite/pull/49), [#50](https://github.com/almond-sh/Ammonite/pull/50), [#51](https://github.com/almond-sh/Ammonite/pull/51), [#52](https://github.com/almond-sh/Ammonite/pull/52), [#53](https://github.com/almond-sh/Ammonite/pull/53), [#57](https://github.com/almond-sh/Ammonite/pull/57), [#60](https://github.com/almond-sh/Ammonite/pull/60))

- **Current Scala 3 versions**: tracks Scala 3 LTS (`3.3.9`), the next LTS (`3.9.0`), and latest (`3.10.1`)
- **Language features in REPL cells & scripts**:
  - Scala 3 `given` imports (wildcard, given, typed-given, renamed, and masked selectors)
  - Top-level `scala.language.*` imports — including experimental features (`captureChecking`, `pureFunctions`, `namedTuples`, etc.) and source versions — hoisted to top level and carried across subsequent cells (without repeating deprecation warnings on later cells)
  - Top-level `export` clauses and `opaque type` definitions
  - Object-only scripts and multi-block scripts with `--class-based` wrappers (including compile caching)
  - Scala 3 macros defined in earlier script blocks
  - Wildcard `val` bindings (`val _ = 1`, `val (a, _) = (1, 2)`), backtick-quoted symbolic names in generated imports, context function `val`s printed without forcing application, and URL-based / nested JARs in the Scala 3 compiler
- **Compiler-based type rendering & output**:
  - Result types on Scala 3 are rendered with Dotty's `ReplPrinter` (with Ammonite wrapper prefixes stripped and in-scope imports respected) and exposed to embedding libraries — fixing verbose/broken `TPrint` output for named tuples, union/intersection types, type aliases, and earlier-cell types
  - Top-level named tuple values print with their field names (e.g. `(name = "a", age = 2)`)
  - Clean reporting for `defined enum`, `defined extension method(s)`, and anonymous `given ... with { ... }` definitions
  - Suppressed compiler warnings on Ammonite-generated wrapper and printer code (including Scala 3.9's E230 `$`-identifier warnings), stopped quoting generated `val resN = ` in error messages, omitted `$ivy`/`$file` placeholder imports and `Compiling .../(console)` lines from output
  - Customizable lazy value placeholders (`lazyValuePlaceholder`) and Scala 3 import printers (`importPrinters`, e.g. for Almond's `--silent-imports`)
- **Line numbers, completions & highlighting**:
  - Accurate line numbers across multi-block scripts and cells starting with comments, plus clean stack traces without bogus unsigned line numbers for wrapper code
  - Deep identifier completions and fixed `$ivy` dependency completions on Scala 3
  - Improved Scala 3 syntax highlighting for unclosed string literals, annotations, and qualified type names

### 10. Binary-Only Cross-Publishing & Runtime Improvements
([#13](https://github.com/almond-sh/Ammonite/pull/13), [#14](https://github.com/almond-sh/Ammonite/pull/14), [#15](https://github.com/almond-sh/Ammonite/pull/15), [#24](https://github.com/almond-sh/Ammonite/pull/24), [#27](https://github.com/almond-sh/Ammonite/pull/27), [#43](https://github.com/almond-sh/Ammonite/pull/43), [#61](https://github.com/almond-sh/Ammonite/pull/61), [#69](https://github.com/almond-sh/Ammonite/pull/69))

- **No more full Scala-version cross-publishing**: every module is published **once per binary Scala version** (`_2.12`, `_2.13`, `_3`), rather than once per Scala patch release (with `ammonite-debug-adapter` published only for `_2.13`). `ammonite-compiler` bundles patch-version-specific compiler adapters and selects the right one at runtime based on the Scala compiler on the classpath.
- **Java 8 compatibility for Scala 2**: Scala 2 builds and their dependencies (`os-lib`, `upickle`/`ujson`) are explicitly targeted and tested on Java 8; when an older Scala 2 compiler (< `2.12.18` / `2.13.11`) fails to read Java 21+ JDK classes, Ammonite reports a clear diagnostic stating which Scala or Java version is required.
- **Direct `jrt:` JDK loading**: reads JDK modules directly from the `jrt:` filesystem instead of exporting and caching JDK runtime JARs on disk.
- **More reliable caches**: script compile caches use 64-bit MD5 hashes for in-memory class files and write files atomically via temporary files; the dependency resolution cache keys on excluded dependencies, repositories, and artifact publications.

## Removals & Breaking Changes Compared to Upstream

If you are migrating from `com.lihaoyi` Ammonite, note the following changes:

- **Maven organization & coordinates**: artifacts are published under **`sh.almond.ammonite`** with binary cross-versions (`_2.12`, `_2.13`, `_3`). `ammonite` no longer depends transitively on `ammonite-compiler`; embedders pair `sh.almond.ammonite::ammonite:<version>` with `sh.almond.ammonite::ammonite-compiler:<version>` and the Scala compiler version they want to run.
- **`os-lib` removed from public & compiler APIs** ([#19](https://github.com/almond-sh/Ammonite/pull/19), [#28](https://github.com/almond-sh/Ammonite/pull/28)): user-facing APIs (`interp.watch`, `interp.load.cp`, `interp.load.module`, `repl.load.exec`, and `@main` script path parameters) now use `java.nio.file.Path` instead of `os.Path`, and `os-lib` is no longer exposed in thin mode or used inside `ammonite-compiler`.
- **Removed obsolete modules, tools & dependencies** ([#1](https://github.com/almond-sh/Ammonite/pull/1), [#20](https://github.com/almond-sh/Ammonite/pull/20), [#26](https://github.com/almond-sh/Ammonite/pull/26), [#30](https://github.com/almond-sh/Ammonite/pull/30), [#31](https://github.com/almond-sh/Ammonite/pull/31)):
  - Removed `sshd`, the old Scalatex documentation site (`readme/`), and the old standalone script-only BSP server (replaced by the in-REPL BSP server above).
  - Removed built-in `grep`, `tail`, `time`, `browse`, `source`, and `desugar` tools, dropping the `javaparser` and `javassist` dependencies from the compiler module.
  - Removed typed REPL bindings (`Bind` / `typename` dependency) and `acyclic`.

## Published Artifacts & Supported Versions

Releases and `main`-branch snapshots are published to Maven Central (and mirrored to GitHub Packages) under organization **`sh.almond.ammonite`**:

| Artifact | Cross-versions | Description |
| --- | --- | --- |
| `ammonite` | `_2.12`, `_2.13`, `_3` | Main CLI entry point (`ammonite.AmmoniteMain`) and script runner |
| `ammonite-compiler` | `_2.12`, `_2.13`, `_3` | Scala compiler integration, preprocessor, and completer (bundles patch-version internals) |
| `ammonite-repl` | `_2.12`, `_2.13`, `_3` | REPL, interpreter, runtime, directive hooks, and in-REPL BSP server |
| `ammonite-repl-api` | `_2.12`, `_2.13`, `_3` | Public `InterpAPI`, `ReplAPI`, and `DebuggerAPI` interfaces |
| `ammonite-util` | `_2.12`, `_2.13`, `_3` | Shared utilities, colors, and model types |
| `ammonite-terminal` | `_2.12`, `_2.13`, `_3` | Interactive terminal front-end |
| `ammonite-directives` | `_2.12`, `_2.13`, `_3` | Zero-dependency `//> using` directive parser (Java 8 compatible even on Scala 3) |
| `ammonite-debugger` | `_2.12`, `_2.13`, `_3` | In-session debugger, DAP client, and JDWP management |
| `ammonite-debug-adapter` | `_2.13` | `scala-debug-adapter` wrapper loaded dynamically in its own classloader |

### Supported Scala & Java Versions

- **Scala 2.12**: `2.12.8`–`2.12.21` (built with `2.12.8`, targets Java 8)
- **Scala 2.13**: `2.13.3`–`2.13.18` (built with `2.13.3`, targets Java 8)
- **Scala 3**: `3.3.9` LTS (targets Java 11), `3.9.0` (targets Java 17), and `3.10.1` (targets Java 17)

## Development

This repository builds with [Mill](https://mill-build.org) (`./mill`). Cross-Scala modules support short version aliases where unambiguous (e.g., `amm[2.13]`, `amm[3]`, `shell[3.10]`):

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
