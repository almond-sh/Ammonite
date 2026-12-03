package ammonite.interp

import java.io.File
import java.nio.charset.StandardCharsets

import ammonite.runtime.Storage
import ammonite.util.{Printer, Util}
import coursierapi.{Dependency, Fetch, Repository}

final class DependencyLoader(
    printer: Printer,
    storage: Storage,
    alreadyLoadedDependencies: Seq[Dependency],
    verboseOutput: Boolean
) {

  private val alwaysExclude = alreadyLoadedDependencies
    .map(dep => (dep.getModule.getOrganization, dep.getModule.getName))
    .toSet

  def load(
      coordinates: Seq[Dependency],
      repositories: => Seq[Repository],
      resolutionHooks: Seq[Fetch => Fetch]
  ): Either[String, Seq[File]] = {
    val repositories0 = repositories
    // The cache is shared by all sessions, which might have different repositories, or
    // different dependencies already loaded (excluded from resolutions), so both are part of
    // the key. The key is a hash, so that repository credentials don't end up in the cache
    // file.
    val cacheKey = (
      Util.md5Hash(
        (repositories0.map("repository:" + _) ++
          alwaysExclude.toVector.sorted.map { case (org, name) => s"exclude:$org:$name" })
          .iterator
          .map(elem => (elem + "\n").getBytes(StandardCharsets.UTF_8))
      ).map("%02x".format(_)).mkString,
      coordinates
    )

    // Resolution hooks can change the result of resolutions in ways the cache key can't
    // account for, so the cache isn't used with them (it isn't updated with them either)
    val cached =
      if (resolutionHooks.isEmpty) storage.ivyCache().get(cacheKey)
      else None

    cached match {
      case Some(res) => Right(res.map(new java.io.File(_)))
      case None =>
        ammonite.runtime.tools.IvyThing.resolveArtifact(
          repositories0,
          coordinates
            .filter(dep => !alwaysExclude((dep.getModule.getOrganization, dep.getModule.getName)))
            .map { dep =>
              alwaysExclude.iterator.foldLeft(Dependency.of(dep))((dep, excl) =>
                dep.addExclusion(excl._1, excl._2)
              )
            },
          verbose = verboseOutput,
          output = printer.errStream,
          hooks = resolutionHooks
        ) match {
          case Right((canBeCached, loaded)) =>
            if (canBeCached)
              storage.ivyCache() = storage.ivyCache().updated(
                cacheKey,
                loaded.map(_.getAbsolutePath)
              )
            Right(loaded)
          case Left(l) =>
            Left(l)
        }
    }
  }
}
