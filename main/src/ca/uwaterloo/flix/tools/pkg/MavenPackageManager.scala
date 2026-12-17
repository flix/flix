/*
 * Copyright 2023 Magnus Madsen
 *
 * Use of this source code is governed by the Apache 2.0 license
 * that can be found in the LICENSE.md file.
 */
package ca.uwaterloo.flix.tools.pkg

import ca.uwaterloo.flix.api.Bootstrap
import ca.uwaterloo.flix.language.ast.SourceLocation
import ca.uwaterloo.flix.tools.pkg.Dependency.MavenDependency
import ca.uwaterloo.flix.util.{Formatter, InternalCompilerException, Result}
import ca.uwaterloo.flix.util.Result.{Err, Ok}

import java.io.PrintStream
import coursier.{Dependency as CoursierDependency, Fetch, Resolve}
import coursier.cache.{Cache, FileCache}
import coursier.util.Task

import java.nio.file.{Files, Path, Paths}

object MavenPackageManager {

  val DirName = "cache"
  private val scalaVersion = "2.13"

  /**
    * Installs all MavenDependencies for a Manifest including transitive
    * dependencies using coursier in the /lib/cache directory of `path`.
    * Returns a list of paths to the downloaded .jars.
    */
  def installAll(manifests: List[Manifest], path: Path)(implicit formatter: Formatter, out: PrintStream): Result[List[Path], PackageError] = {
    out.println("Resolving Maven dependencies...")

    val depStrings = manifests.flatMap(manifest => getMavenDependencyStrings(manifest))

    // Do not initialize coursier if there is nothing to resolve.
    if (depStrings.isEmpty) return Ok(Nil)

    val libPath = Bootstrap.getLibraryDirectory(path).resolve(DirName)
    val cacheString = libPath.toString
    Files.createDirectories(Paths.get(cacheString))

    Result.sequence(depStrings.map(createCoursierDependencies)).flatMap { deps =>
      val l = try {
        val cache: Cache[Task] = FileCache().withLocation(cacheString)

        val res = deps.foldLeft(Resolve())((res, dep) => res.addDependencies(dep))
        val resolution = res.copy(cache = cache).run()

        val fetch = resolution.dependencies.foldLeft(Fetch())(
          (f, dep) => {
            out.println(s"  Adding `${formatter.blue(dep.module.toString)}' (${formatter.cyan(s"v${dep.versionConstraint.asString}")}).")
            f.addDependencies(dep)
        })
        out.println("  Running Maven dependency resolver.")
        val paths = fetch.withCache(cache).run()
        paths.map(_.toPath).toList
      } catch {
        case e: Exception =>
          out.println(e.getMessage)
          //Shortens the error message to just give the name of the dependency
          val message = e.getMessage.replaceAll("[^a-zA-Z0-9:. ]", "/").split('/').apply(0)
          return Err(PackageError.CoursierError(message))
      }
      Ok(l)
    }
  }

  /**
    * Finds the MavenDependencies for a Manifest
    * and converts them to Strings.
    */
  private def getMavenDependencyStrings(manifest: Manifest): List[String] = {
    manifest.dependencies.collect {
      case dep: MavenDependency => dep
    }.map(dep => s"${dep.groupId}:${dep.artifactId}:${dep.versionTag}")
  }

  /**
    * Creates Coursier dependencies from a list of Strings
    */
  private def createCoursierDependencies(depString: String): Result[CoursierDependency, PackageError] =
    coursier.parse.DependencyParser.dependency(depString, scalaVersion) match {
      case Left(error) => throw InternalCompilerException(s"Coursier error: $error", SourceLocation.Unknown)
      case Right(cDep) => Ok(cDep)
    }

}
