/*
 * Copyright 2023 Magnus Madsen
 *
 * Use of this source code is governed by the Apache 2.0 license
 * that can be found in the LICENSE.md file.
 */
package ca.uwaterloo.flix.api

import ca.uwaterloo.flix.api.Bootstrap.{EXT_CLASS, EXT_FLIX, EXT_FPKG, EXT_JAR, FLIX_TOML, LICENSE, PACKAGES_LOCK, README}
import ca.uwaterloo.flix.api.effectlock.{EffectLock, EffectLockfile, EffectLockfileParser}
import ca.uwaterloo.flix.api.lsp.FormatterLsp as LspFormatter
import ca.uwaterloo.flix.language.CompilationMessage
import ca.uwaterloo.flix.language.ast.shared.{Mountpoint, Origin, PackageId, SecurityContext}
import ca.uwaterloo.flix.language.ast.{Scheme, TypedAst}
import ca.uwaterloo.flix.language.jvm.ClassDescs
import ca.uwaterloo.flix.language.phase.jvm.JvmClass

import java.lang.constant.ClassDesc
import ca.uwaterloo.flix.runtime.{CompilationResult, JvmLoader}
import ca.uwaterloo.flix.runtime.shell.FileWatcher
import ca.uwaterloo.flix.tools.{Stat, Tester}
import ca.uwaterloo.flix.tools.doc.{HtmlDocumentor, MissingDoc}
import ca.uwaterloo.flix.tools.pkg.github.GitHub
import ca.uwaterloo.flix.tools.pkg.{Dependency, FlixPackageManager, JarPackageManager, Lockfile, LockfileParser, Manifest, ManifestParser, MavenPackageManager, PackageError, PackageSpec, ReleaseError, SemVer}
import ca.uwaterloo.flix.util.Result.{Err, Ok}
import ca.uwaterloo.flix.util.{Build, FileOps, Formatter, Options, Result}
import org.tomlj.Toml

import java.io.{IOException, PrintStream}
import java.nio.file.{FileSystems, Files, LinkOption, Path, StandardCopyOption}
import java.util.zip.{ZipInputStream, ZipOutputStream}
import scala.annotation.tailrec
import scala.collection.mutable
import scala.io.StdIn.readLine
import scala.jdk.CollectionConverters.IterableHasAsScala
import scala.util.{Failure, Success, Using}


object Bootstrap {

  /**
    * Initializes a new flix project at the given path `p`.
    *
    * The project must not already exist.
    */
  def init(p: Path)(implicit out: PrintStream): Result[Unit, BootstrapError] = {
    //
    // Check that the current working directory is usable.
    //
    if (!Files.isDirectory(p) || !Files.isReadable(p) || !Files.isWritable(p)) {
      return Result.Err(BootstrapError.FileError(s"The directory: '$p' is not accessible. Aborting."))
    }

    //
    // Compute the name of the package based on the directory name.
    //
    val packageName = getPackageName(p)

    //
    // Compute all the directories and files we intend to create.
    //
    val sourceDirectory = getSourceDirectory(p)
    val testDirectory = getTestDirectory(p)
    val workflowsDirectory = getWorkflowsDirectory(p)

    val manifestFile = getManifestFile(p)
    val gitignoreFile = getGitIgnoreFile(p)
    val licenseFile = getLicenseFile(p)
    val readmeFile = getReadmeFile(p)
    val mainSourceFile = getMainSourceFile(p)
    val mainTestFile = getMainTestFile(p)
    val buildAndTestWorkflowFile = getBuildAndTestWorkflowFile(p)

    //
    // Create the project directories and files.
    //
    FileOps.newDirectoryIfAbsent(sourceDirectory)
    FileOps.newDirectoryIfAbsent(testDirectory)
    FileOps.newDirectoryIfAbsent(workflowsDirectory)

    FileOps.newFileIfAbsent(manifestFile) {
      s"""[package]
         |version = "0.1.0"
         |flix    = "${Version.CurrentVersion}"
         |
         |# repository = "github:<owner>/$packageName"
         |""".stripMargin
    }

    FileOps.newFileIfAbsent(gitignoreFile) {
      s"""*.$EXT_FPKG
         |*.$EXT_JAR
         |.GITHUB_TOKEN
         |$artifactDirectoryRaw
         |$buildDirectoryRaw
         |$libDirectoryRaw
         |crash_report_*.txt
         |""".stripMargin
    }

    FileOps.newFileIfAbsent(licenseFile) {
      """Enter license information here.
        |""".stripMargin
    }

    FileOps.newFileIfAbsent(readmeFile) {
      s"""# $packageName
         |
         |Enter some useful information.
         |
         |""".stripMargin
    }

    FileOps.newFileIfAbsent(mainSourceFile) {
      """// The main entry point.
        |def main(): Unit \ IO =
        |    println("Hello World!")
        |""".stripMargin
    }

    FileOps.newFileIfAbsent(mainTestFile) {
      """@Test
        |def test01(): Unit \ Assert = Assert.assertEq(expected = 2, 1 + 1)
        |""".stripMargin
    }

    FileOps.newFileIfAbsent(buildAndTestWorkflowFile) {(
      """name: Build and Test
        |
        |on:
        |  pull_request:
        |  push:
        |    branches: [ main, master ]
        |
        |jobs:
        |  build-and-test:
        |    runs-on: ubuntu-latest
        |    steps:
        |      - name: Check out
        |        uses: actions/checkout@v5
        |
        |      - name: Install JDK 21
        |        uses: actions/setup-java@v4
        |        with:
        |          distribution: 'temurin'
        |          java-version: '21'
        |
        |      - name: Read Flix version from """ + FLIX_TOML + """
        |        id: flix
        |        run: |
        |          version=$(grep -E '^"?flix"?[[:space:]]*=' """ + FLIX_TOML + """ \
        |            | head -n1 \
        |            | sed -E 's/.*"([^"]+)"[[:space:]]*$/\1/')
        |          echo "version=$version" >> "$GITHUB_OUTPUT"
        |
        |      - name: Download Flix
        |        run: |
        |          curl -fsSL -o flix.jar \
        |            "https://github.com/flix/flix/releases/download/v${{ steps.flix.outputs.version }}/flix.jar"
        |
        |      - name: Check
        |        run: java -jar flix.jar check
        |
        |      - name: Test
        |        run: java -jar flix.jar test
        |""").stripMargin
    }
    Result.Ok(())
  }

  /**
    * Adds the packages `specs` to the dependencies of the project at `p` and installs them.
    *
    * Each of `specs` is a package identifier with an optional version, e.g. `flix/museum-clerk`
    * or `flix/museum-clerk@1.1.0`, see [[PackageSpec.mkPackageSpec]]. A package that is asked for
    * at no particular version is added at its newest release. The version is a lower bound, so
    * the package may still be built at a newer one if another dependency requires it. A package
    * is named at most once, see [[parsePackageSpecs]].
    *
    * The packages are added together or not at all. The dependencies are written to `flix.toml`
    * at once and the project is then bootstrapped once, so that `lib/` and `packages.lock`
    * describe the project as it is now declared. Every package is checked against the manifest
    * before GitHub is asked for any version, and every version is chosen before the user is asked
    * for any mount, so that a mount is not asked for only to be thrown away by a later package.
    *
    * The manifest is written as a whole rather than edited in place, so comments do not
    * survive. Nothing else is lost: a manifest declares only what [[Manifest]] models.
    * `flix.toml` is the package manager's file to write.
    *
    * A project that does not resolve cannot be built, so a resolution that fails with the
    * dependencies added puts the manifest that was there back, as does any failure before it.
    */
  def install(p: Path, specs: List[String], token: Option[String], assumeYes: Boolean)(implicit formatter: Formatter, out: PrintStream): Result[Unit, BootstrapError] = {
    val pkgs = parsePackageSpecs(specs, "install", allowVersion = true) match {
      case Ok(pkgs) => pkgs
      case Err(e) => return Err(e)
    }

    val tomlPath = getManifestFile(p)
    if (!Files.exists(tomlPath)) {
      return Err(BootstrapError.NoProject(tomlPath))
    }

    for {
      manifest <- ManifestParser.parse(tomlPath).mapErr(BootstrapError.ManifestParseError.apply)
      _ <- Result.traverse(pkgs)(pkg => checkUndeclared(manifest, pkg.id))
      versions <- Result.traverse(pkgs)(pkg => selectVersion(pkg, token))
      deps <- mkDependencies(manifest, pkgs.map(pkg => pkg.id).zip(versions), assumeYes)
      _ <- rewriteManifest(p, manifest.copy(dependencies = manifest.dependencies ++ deps), token,
        deps.map(dep => s"Added '${dep.id.shortName}' v${dep.version}, mounted at '${dep.mount}'."))
    } yield ()
  }

  /**
    * Removes the packages `specs` from the dependencies of the project at `p`.
    *
    * Each of `specs` is a package identifier, e.g. `flix/museum-clerk` or
    * `github:flix/museum-clerk`. It carries no version: a package is declared at one version, so
    * there is nothing to choose between. A package is named at most once, see
    * [[parsePackageSpecs]].
    *
    * The packages are removed together or not at all. The declarations are dropped from
    * `flix.toml` at once and the project is then bootstrapped once, so that `packages.lock`
    * describes the project as it is now declared. Only what the project declares can be removed:
    * a package that is reached through another dependency is that dependency's to declare, and
    * stays.
    *
    * What a removed package left in `lib/` stays as well. A package is loaded because the
    * resolution installs it and not because it is on disk, so what is left is inert.
    *
    * The manifest is rewritten as a whole, see [[install]], and a failure puts back the bytes
    * that were there.
    */
  def remove(p: Path, specs: List[String], token: Option[String])(implicit formatter: Formatter, out: PrintStream): Result[Unit, BootstrapError] = {
    val pkgs = parsePackageSpecs(specs, "remove", allowVersion = false) match {
      case Ok(pkgs) => pkgs
      case Err(e) => return Err(e)
    }

    val tomlPath = getManifestFile(p)
    if (!Files.exists(tomlPath)) {
      return Err(BootstrapError.NoProject(tomlPath))
    }

    for {
      manifest <- ManifestParser.parse(tomlPath).mapErr(BootstrapError.ManifestParseError.apply)
      deps <- Result.traverse(pkgs)(pkg => findDeclared(manifest, pkg.id))
      _ <- rewriteManifest(p, manifest.copy(dependencies = manifest.dependencies.filterNot(d => deps.contains(d))), token,
        deps.map(dep => s"Removed '${dep.id.shortName}' v${dep.version}, which was mounted at '${dep.mount}'."))
    } yield ()
  }

  /**
    * Changes the versions of the packages `specs` in the dependencies of the project at `p`.
    *
    * Each of `specs` is a package identifier with an optional version, e.g. `flix/museum-clerk`
    * or `flix/museum-clerk@1.1.0`, see [[PackageSpec.mkPackageSpec]]. A package that is asked for
    * at no particular version is moved to the newest release that shares a major with the
    * version it is declared at, see [[selectUpgradeVersion]]. A version that is asked for is
    * taken as it is asked for, which includes another major, and a version below the one that is
    * declared: a declaration is a version to pin as well as a version to raise. A package is
    * named at most once, see [[parsePackageSpecs]].
    *
    * A command that names no package at all is one for every package the project declares, each
    * moved to the newest release of the major it is declared at. It reports only the packages
    * that change: a project has more packages that are current than there is reason to read
    * about. A newer major is still reported rather than taken, so a package is never moved
    * across a major without being named.
    *
    * Only the version changes. The mount, the security context, and whether the dependency is
    * written as a version or as a table are the ones that were declared, which is what this
    * command has over removing the package and adding it again.
    *
    * Only what the project declares can be changed: the version of a package that is reached
    * through another dependency is that dependency's to declare.
    *
    * The packages are changed together or not at all, and the project is bootstrapped once with
    * all of them changed. Packages whose majors have to move together can only be moved this
    * way: a package whose new version requires a new major of another does not resolve with
    * either one changed on its own.
    *
    * The manifest is rewritten as a whole, see [[install]], and a failure puts back the bytes
    * that were there. A package that already declares the version it would be given is left
    * alone, and a command in which no package changes rewrites nothing.
    */
  def upgrade(p: Path, specs: List[String], token: Option[String])(implicit formatter: Formatter, out: PrintStream): Result[Unit, BootstrapError] = {
    val named = parsePackageSpecs(specs, "upgrade", allowVersion = true) match {
      case Ok(pkgs) => pkgs
      case Err(e) => return Err(e)
    }

    val tomlPath = getManifestFile(p)
    if (!Files.exists(tomlPath)) {
      return Err(BootstrapError.NoProject(tomlPath))
    }

    for {
      manifest <- ManifestParser.parse(tomlPath).mapErr(BootstrapError.ManifestParseError.apply)
      pkgs = if (named.isEmpty) manifest.flixDependencies.map(dep => PackageSpec(dep.id, None)) else named
      deps <- Result.traverse(pkgs)(pkg => findDeclared(manifest, pkg.id))
      upgrades <- Result.traverse(pkgs.zip(deps)) { case (pkg, dep) => selectUpgradeVersion(pkg, dep, token).map(upgrade => (dep, upgrade)) }
      (unchanged, changed) = upgrades.partition { case (dep, upgrade) => upgrade.version == dep.version }
      // A command that names its packages says of each whether it changed. A command that names
      // none says only what changed: a project has more packages that are current than there is
      // reason to read about.
      _ = if (named.nonEmpty) unchanged.foreach { case (dep, upgrade) => out.println(formatter.green(s"${dep.id.shortName} is already at v${upgrade.version}.")) }
      _ <- if (changed.isEmpty) {
        if (named.isEmpty) out.println(formatter.green("All dependencies are up to date."))
        Ok(())
      } else {
        val dependencies = changed.foldLeft(manifest.dependencies) { case (acc, (dep, upgrade)) => replaceVersion(acc, dep, upgrade.version) }
        rewriteManifest(p, manifest.copy(dependencies = dependencies), token,
          changed.map { case (dep, upgrade) => s"${if (upgrade.version > dep.version) "Upgraded" else "Downgraded"} '${dep.id.shortName}' v${dep.version} -> v${upgrade.version}." })
      }
      _ = reportNewerMajors(upgrades)
    } yield ()
  }

  /**
    * Reports the packages of `upgrades` that have a newer major than the version they are given.
    *
    * A major is reported after the versions that changed, and not while they are being chosen: it
    * is the one thing the command did not do, and a command that did nothing at all, because it
    * failed, has nothing to add to.
    */
  private def reportNewerMajors(upgrades: List[(Dependency.FlixDependency, Upgrade)])(implicit formatter: Formatter, out: PrintStream): Unit = {
    val newer = upgrades.collect { case (dep, Upgrade(_, Some(major))) => (dep.id, major) }
    if (newer.nonEmpty) {
      out.println()
      out.println(if (newer.sizeIs == 1) "A newer major release is available, ask for it by name:" else "Newer major releases are available, ask for them by name:")
      newer.foreach { case (id, major) => out.println(s"  ${formatter.cyan(s"flix upgrade ${id.shortName}@$major")}") }
    }
  }

  /**
    * The version to declare a package at, and the newer major that was not taken, if there is one.
    */
  private case class Upgrade(version: SemVer, newerMajor: Option[SemVer])

  /**
    * Returns `specs` as package specifications, or an error for the first that is not one.
    *
    * A version is refused when `allowVersion` is false, as it is for a package to remove, and the
    * error then names `command`, the command the specifications were given to.
    *
    * A package is named at most once, however it is written: `flix/museum-clerk` and
    * `github:flix/museum-clerk@2.1.3` name the same package. A package that is named twice is
    * either asked for twice or asked for at two versions, and a project declares a package once,
    * at one version.
    */
  private def parsePackageSpecs(specs: List[String], command: String, allowVersion: Boolean): Result[List[PackageSpec], BootstrapError] =
    Result.traverse(specs) { spec =>
      PackageSpec.mkPackageSpec(spec) match {
        case Some(s) if s.version.isDefined && !allowVersion => Err(BootstrapError.UnexpectedVersion(command, s.id))
        case Some(s) => Ok(s)
        case None => Err(BootstrapError.IllegalPackageSpec(spec))
      }
    }.flatMap { pkgs =>
      val ids = pkgs.map(pkg => pkg.id)
      ids.find(id => ids.count(other => other == id) > 1) match {
        case Some(id) => Err(BootstrapError.DuplicatePackageSpec(id))
        case None => Ok(pkgs)
      }
    }

  /**
    * Returns a dependency on each of `pkgs`, at the version it is paired with and under the mount
    * that [[selectMount]] chooses for it.
    *
    * The mounts are chosen in order, and each is taken before the next is chosen, so that two
    * packages whose mounts would be the same are not both given it.
    */
  private def mkDependencies(manifest: Manifest, pkgs: List[(PackageId, SemVer)], assumeYes: Boolean)(implicit formatter: Formatter, out: PrintStream): Result[List[Dependency.FlixDependency], BootstrapError] = {
    val deps = mutable.ListBuffer.empty[Dependency.FlixDependency]
    for ((id, version) <- pkgs) {
      selectMount(manifest.copy(dependencies = manifest.dependencies ++ deps), id, assumeYes) match {
        case Ok(mount) => deps += Dependency.FlixDependency(id, version, mount, SecurityContext.Default)
        case Err(e) => return Err(e)
      }
    }
    Ok(deps.toList)
  }

  /**
    * Returns `dependencies` with `dep` declared at `version`.
    *
    * The declaration is replaced where it is, rather than dropped and added, so that everything
    * it declares besides the version is kept, and so that it stays where it is in the file.
    */
  private def replaceVersion(dependencies: List[Dependency], dep: Dependency.FlixDependency, version: SemVer): List[Dependency] =
    dependencies.map {
      case d if d == dep => dep.copy(version = version)
      case d => d
    }

  /**
    * Returns an error if `manifest` already declares a dependency on `id`.
    *
    * A package occurs at most once in `[dependencies]`, so a package that is already there is
    * one to change the version of, and not one to add again.
    */
  private def checkUndeclared(manifest: Manifest, id: PackageId): Result[Unit, BootstrapError] =
    manifest.flixDependencies.find(dep => dep.id == id) match {
      case Some(dep) => Err(BootstrapError.DependencyAlreadyDeclared(id, dep.version))
      case None => Ok(())
    }

  /**
    * Returns the dependency on `id` that `manifest` declares, or an error if it declares none.
    *
    * A package that the project does not declare is not one it can drop or change, whether it is
    * unknown or is reached through another dependency: what that dependency requires is its own
    * to declare.
    */
  private def findDeclared(manifest: Manifest, id: PackageId): Result[Dependency.FlixDependency, BootstrapError] =
    manifest.flixDependencies.find(dep => dep.id == id) match {
      case Some(dep) => Ok(dep)
      case None => Err(BootstrapError.DependencyNotDeclared(id))
    }

  /**
    * Returns the version of `pkg` to declare: the one it asks for, if it asks for one, and the
    * newest release of the package otherwise.
    *
    * A version that is asked for is taken as it is asked for, and not checked against the
    * releases. Reading the listing costs a request against the API rate limit, and a version
    * that was never released is reported by the resolution that follows anyway, which finds no
    * manifest to download. A package that is asked for at no version has to be looked up, since
    * the newest release is not knowable without the listing.
    */
  private def selectVersion(pkg: PackageSpec, token: Option[String]): Result[SemVer, BootstrapError] = pkg.version match {
    case Some(version) => Ok(version)
    case None =>
      for {
        versions <- releaseVersions(pkg.id, token)
        version <- versions.maxOption match {
          case Some(v) => Ok(v)
          case None => Err(BootstrapError.NoReleases(pkg.id))
        }
      } yield version
  }

  /**
    * Returns the version to declare `dep` at: the one that `pkg` asks for, if it asks for one,
    * and otherwise the newest release that shares a major with the version that is declared.
    *
    * A major is a compatibility boundary, both for what a package can be built alongside -- see
    * [[FlixPackageManager.selectVersion]] -- and for what the code that uses it can expect, so
    * an upgrade that is not asked for a version stays within the major that is declared. A newer
    * major is returned rather than taken, to be reported once the command is done, see
    * [[reportNewerMajors]]: it is there to move to, but not without being asked for by name.
    *
    * The version that is declared is never lowered, whatever was released: a package whose
    * declared version is newer than any release of its major stays where it is.
    */
  private def selectUpgradeVersion(pkg: PackageSpec, dep: Dependency.FlixDependency, token: Option[String]): Result[Upgrade, BootstrapError] = pkg.version match {
    case Some(version) => Ok(Upgrade(version, None))
    case None =>
      releaseVersions(pkg.id, token).flatMap { versions =>
        if (versions.isEmpty) {
          Err(BootstrapError.NoReleases(pkg.id))
        } else {
          val newerMajor = versions.filter(v => v.major > dep.version.major).maxOption
          Ok(Upgrade((dep.version :: versions.filter(v => v.major == dep.version.major)).max, newerMajor))
        }
      }
  }

  /**
    * Returns the versions of `id` that have been released.
    */
  private def releaseVersions(id: PackageId, token: Option[String]): Result[List[SemVer], BootstrapError] =
    GitHub.getReleaseVersions(GitHub.Project.mkProject(id), token).mapErr(BootstrapError.FlixPackageError.apply)

  /**
    * Returns the mount to declare the dependency on `id` under.
    *
    * The name of the package is used when it can be: it is what the package is known as. It
    * cannot always, since a package name may hold `-` and may begin with a digit, neither of
    * which a mount may. The user is then asked, and is offered the name with its separators
    * removed and its parts capitalized -- `museum-clerk` becomes `MuseumClerk` -- when that is a
    * mount. They are asked as well when the name is taken by another dependency, since only they
    * know which of the two should be reached under it.
    *
    * A run that cannot ask, because it was told to assume yes, takes the offer it would have
    * made, and fails if it has none.
    */
  private def selectMount(manifest: Manifest, id: PackageId, assumeYes: Boolean)(implicit formatter: Formatter, out: PrintStream): Result[Mountpoint, BootstrapError] = {
    val taken = manifest.mounts.keySet

    def available(s: String): Option[Mountpoint] = Mountpoint.mkMountpoint(s).filter(m => !taken.contains(m))

    available(id.name) match {
      case Some(mount) => Ok(mount)
      case None =>
        val offer = available(mkMountName(id.name))
        if (assumeYes) {
          offer match {
            case Some(mount) => Ok(mount)
            case None => Err(BootstrapError.NoMount(id))
          }
        } else {
          askMount(id, offer, taken)
        }
    }
  }

  /**
    * Returns `s` with its separators removed and its parts capitalized: `museum-clerk` becomes
    * `MuseumClerk`.
    *
    * The result is not always a mount either: a name that begins with a digit still does.
    */
  private def mkMountName(s: String): String =
    s.split("[-_]").filter(part => part.nonEmpty).map(part => part.capitalize).mkString

  /**
    * Asks which mount to declare the dependency on `id` under, until the answer is one that can
    * be written before `::` and that no other dependency is mounted at.
    *
    * An empty answer takes `offer`, if there is one. An answer that cannot be given, because the
    * input has ended, is not one to wait for.
    */
  private def askMount(id: PackageId, offer: Option[Mountpoint], taken: Set[Mountpoint])(implicit formatter: Formatter, out: PrintStream): Result[Mountpoint, BootstrapError] = {
    val example = offer.map(mount => mount.toString).getOrElse("Clerk")
    out.println(s"${formatter.blue(id.toString)} is reached through a mount, as in '${formatter.cyan(s"use $example::greet")}'.")

    @tailrec
    def loop(): Result[Mountpoint, BootstrapError] = {
      out.print(s"Mount${offer.map(m => s" [$m]").getOrElse("")}: ")
      val line = readLine()
      if (line == null) {
        Err(BootstrapError.NoMount(id))
      } else line.trim match {
        case "" => offer match {
          case Some(mount) => Ok(mount)
          case None => loop()
        }
        case answer => Mountpoint.mkMountpoint(answer) match {
          case None =>
            out.println(s"${formatter.red(answer)} cannot be written before '::': a mount is a letter followed by letters, digits, and underscores, and is not a keyword.")
            loop()
          case Some(mount) if taken.contains(mount) =>
            out.println(s"${formatter.red(mount.toString)} is already the mount of another dependency.")
            loop()
          case Some(mount) => Ok(mount)
        }
      }
    }

    loop()
  }

  /**
    * Writes `updated` to the `flix.toml` of the project at `p`, and then bootstraps the project
    * so that its dependencies are the ones it now declares. Reports each of `successes` once they
    * are.
    *
    * The dependencies are written in the form the manifest that was there declared them in, see
    * [[Manifest.format]].
    *
    * The manifest that was there is put back if the project does not resolve with the
    * dependencies changed, so that a command that fails leaves a project that still builds. What
    * is put back are the bytes that were read, and not the manifest that was parsed from them,
    * so a failure costs neither the comments nor the keys that a rewrite would.
    */
  private def rewriteManifest(p: Path, updated: Manifest, token: Option[String], successes: List[String])(implicit formatter: Formatter, out: PrintStream): Result[Unit, BootstrapError] = {
    val tomlPath = getManifestFile(p)

    val original = try {
      Files.readString(tomlPath)
    } catch {
      case e: IOException => return Err(BootstrapError.FileError(s"Unable to read '$FLIX_TOML': ${e.getMessage}"))
    }

    try {
      FileOps.writeString(tomlPath, Manifest.format(updated, Toml.parse(original)))
    } catch {
      case e: IOException => return Err(BootstrapError.FileError(s"Unable to write '$FLIX_TOML': ${e.getMessage}"))
    }

    bootstrap(p, token) match {
      case Ok(_) =>
        successes.foreach(success => out.println(formatter.green(success)))
        Ok(())
      case Err(e) =>
        try {
          FileOps.writeString(tomlPath, original)
        } catch {
          // The failure that stopped the command is the one to report, but a manifest that could
          // not be put back is not something to leave unsaid.
          case _: IOException => out.println(s"Unable to restore '$FLIX_TOML'. It no longer declares the dependencies the project was built with.")
        }
        Err(e)
    }
  }

  /**
    * Deletes all compiled `.class` files, generated documentation, and pretty printed ASTs under
    * the build directory of the project at `p`, and all jars and packages under its artifact
    * directory, and removes any now-empty directories (including the `build` and `artifact`
    * directories themselves). Performs safety checks to ensure:
    *  - `p` is a Flix project (manifest present),
    *  - no root or home directories are targeted,
    *  - no ancestor of the project directory is targeted,
    *  - every file in the build directory is a valid class file, a generated documentation file, or
    *    a pretty printed AST,
    *  - every file in the artifact directory is a jar, a package, or the manifest copied there by
    *    `build-pkg`.
    *
    * Every file in both directories is checked before any file is deleted.
    *
    * The project is not bootstrapped: its manifest is not read, and its dependencies are neither
    * resolved nor installed. A project is cleaned without the network, and can be cleaned when its
    * manifest does not parse or its dependencies do not resolve.
    *
    * Returns `Ok(())` on success or `Err(...)` on validation or IO failures.
    */
  def clean(p: Path): Result[Unit, BootstrapError] = {
    // Ensure project mode
    val tomlPath = getManifestFile(p)
    if (!Files.exists(tomlPath)) {
      return Err(BootstrapError.NoProject(tomlPath))
    }

    // Ensure `cwd` is not dangerous
    val cwd = Path.of(System.getProperty("user.dir"))
    checkForSystemPath(cwd) match {
      case Err(e) => return Err(e)
      case Ok(()) => ()
    }

    // Ensure `p` is not dangerous
    checkForSystemPath(p) match {
      case Err(e) => return Err(e)
      case Ok(()) => ()
    }

    val buildDir = getBuildDirectory(p)
    val classDir = getClassDirectory(p)
    val docDir = getDocumentationDirectory(p)
    val astDir = getAstDirectory(p)
    val artifactDir = getArtifactDirectory(p)

    // Ensure `buildDir` is not dangerous
    checkForDangerousPath(buildDir, p) match {
      case Err(e) => return Err(e)
      case Ok(()) => ()
    }

    // Ensure `artifactDir` is not dangerous
    checkForDangerousPath(artifactDir, p) match {
      case Err(e) => return Err(e)
      case Ok(()) => ()
    }

    // Ensure all files in `buildDir` are valid class files, documentation files, or AST files.
    val buildFiles = FileOps.getFilesIn(buildDir, Int.MaxValue).map(_.normalize())
    for (file <- buildFiles) {
      if (file.startsWith(classDir)) {
        isValidClassFile(file, p) match {
          case Err(e) => return Err(e)
          case Ok(()) => ()
        }
      } else if (file.startsWith(docDir)) {
        isValidDocumentFile(file, p) match {
          case Err(e) => return Err(e)
          case Ok(()) => ()
        }
      } else if (file.startsWith(astDir)) {
        isValidAstFile(file, p) match {
          case Err(e) => return Err(e)
          case Ok(()) => ()
        }
      } else {
        return Err(BootstrapError.FileError(s"Unexpected directory in build directory: '${p.relativize(file)}'"))
      }

      checkForDangerousPath(file, p) match {
        case Err(e) => return Err(e)
        case Ok(()) => ()
      }
    }

    // Ensure all files in `artifactDir` are jar files, package files, or the copied manifest.
    val artifactFiles = FileOps.getFilesIn(artifactDir, Int.MaxValue).map(_.normalize())
    for (file <- artifactFiles) {
      isValidArtifactFile(file, p) match {
        case Err(e) => return Err(e)
        case Ok(()) => ()
      }

      checkForDangerousPath(file, p) match {
        case Err(e) => return Err(e)
        case Ok(()) => ()
      }
    }

    // Delete only once every file in both directories has been checked.
    for {
      _ <- deleteDirectory(buildDir, buildFiles, p)
      _ <- deleteDirectory(artifactDir, artifactFiles, p)
    } yield ()
  }

  /**
    * Deletes all `.class` files under the class directory of the project at `p`, and removes any
    * now-empty directories (including the class directory itself).
    *
    * Every file in the class directory is checked to be a valid class file before any file is
    * deleted.
    */
  private def cleanClassDirectory(p: Path): Result[Unit, BootstrapError] = {
    val classDir = getClassDirectory(p)

    // Ensure `classDir` is not dangerous
    checkForDangerousPath(classDir, p) match {
      case Err(e) => return Err(e)
      case Ok(()) => ()
    }

    // Ensure all files in `classDir` are valid class files.
    val classFiles = FileOps.getFilesIn(classDir, Int.MaxValue).map(_.normalize())
    for (file <- classFiles) {
      isValidClassFile(file, p) match {
        case Err(e) => return Err(e)
        case Ok(()) => ()
      }

      checkForDangerousPath(file, p) match {
        case Err(e) => return Err(e)
        case Ok(()) => ()
      }
    }

    // Delete only once every file has been checked.
    deleteDirectory(classDir, classFiles, p)
  }

  /**
    * Deletes `files`, which are the files in `dir`, and then every directory in `dir`, innermost
    * first, including `dir` itself.
    */
  private def deleteDirectory(dir: Path, files: List[Path], p: Path): Result[Unit, BootstrapError] = {
    // Delete files
    for (file <- files) {
      FileOps.delete(file) match {
        case Err(e) => return Err(BootstrapError.FileError(s"Failed to delete file '$file': $e"))
        case Ok(_) => ()
      }
    }

    // Delete empty directories
    // Visit in reverse order to delete the innermost directories first
    val directories = FileOps.getDirectoriesIn(dir, Int.MaxValue).map(_.normalize())
    for (d <- directories.reverse) {
      checkForDangerousPath(d, p) match {
        case Err(e) => return Err(e)
        case Ok(()) => ()
      }

      FileOps.delete(d) match {
        case Err(e) => return Err(BootstrapError.FileError(s"Failed to delete directory '$d': $e"))
        case Ok(_) => ()
      }
    }

    Ok(())
  }

  /**
    * Returns `Err` if `path` is one of the following:
    *   - A root directory of the system
    *   - The user's home directory (`"user.home"` system property, using [[System.getProperty]])
    *   - Any ancestor of the project directory `p`
    *
    * Returns `Ok(())` otherwise.
    */
  private def checkForDangerousPath(path: Path, p: Path): Result[Unit, BootstrapError] = {
    checkForSystemPath(path) match {
      case Err(e) => return Err(e)
      case Ok(()) => ()
    }
    checkForAncestor(path, p) match {
      case Err(e) => return Err(e)
      case Ok(()) => ()
    }
    Ok(())
  }

  /** Returns `Err` if `path` is either a root directory or the user's home directory.
    *
    * @see [[checkForRootDir]]
    * @see [[checkForHomeDir]]
    */
  private def checkForSystemPath(path: Path): Result[Unit, BootstrapError] = {
    checkForRootDir(path) match {
      case Err(e) => return Err(e)
      case Ok(()) => ()
    }
    checkForHomeDir(path) match {
      case Err(e) => return Err(e)
      case Ok(()) => ()
    }
    Ok(())
  }

  /** Returns `Err` if `path` is a root directory. */
  private def checkForRootDir(path: Path): Result[Unit, BootstrapError] = {
    val roots = FileSystems.getDefault.getRootDirectories.asScala.toList.map(_.normalize())
    if (roots.contains(path.normalize())) {
      return Err(BootstrapError.FileError("Refusing to delete file in root directory."))
    }
    Ok(())
  }

  /** Returns `Err` if `path` is the user's home directory. */
  private def checkForHomeDir(path: Path): Result[Unit, BootstrapError] = {
    val home = Path.of(System.getProperty("user.home"))
    if (home.normalize() == path.normalize()) {
      return Err(BootstrapError.FileError("Refusing to delete file in home directory."))
    }
    Ok(())
  }

  /** Returns `Err` if `path` is an ancestor of the project directory `p`. */
  private def checkForAncestor(path: Path, p: Path): Result[Unit, BootstrapError] = {
    if (p.normalize().startsWith(path.normalize())) {
      return Err(BootstrapError.FileError(s"Refusing to delete file in ancestor of project directory: '${path.normalize()}"))
    }
    Ok(())
  }

  /** Returns `Err` if `path` is not a class file that could be produced by `build-classes` in the project at `p`. */
  private def isValidClassFile(path: Path, p: Path): Result[Unit, BootstrapError] = {
    if (!FileOps.checkExt(path, "class")) {
      return Err(BootstrapError.FileError(s"Unexpected file extension in build directory (only '.class' files are allowed): '${p.relativize(path)}'"))
    }
    if (!FileOps.isClassFile(path)) {
      return Err(BootstrapError.FileError(s"Invalid class file in build directory: '${p.relativize(path)}'"))
    }

    Ok(())
  }

  /** Returns `Err` if `path` is not a file that could be produced by [[HtmlDocumentor]] in the project at `p`. */
  private def isValidDocumentFile(path: Path, p: Path): Result[Unit, BootstrapError] = {
    val knownFiles = List("favicon.png", "highlight.css", "highlight.js", "index.js", "styles.css")
    if (knownFiles.contains(path.getFileName.toString)) {
      return Ok(())
    }
    if (FileOps.checkExt(path, "html")) {
      return Ok(())
    }
    val iconsDir = getDocumentationDirectory(p).resolve("./icons/").normalize()
    if (path.startsWith(iconsDir) && FileOps.checkExt(path, "svg")) {
      return Ok(())
    }

    Err(BootstrapError.FileError(s"Unexpected file '${p.relativize(path)}'. Refusing to run 'clean'."))
  }

  /** Returns `Err` if `path` is not a file that could be produced by `AstPrinter` in the project at `p`. */
  private def isValidAstFile(path: Path, p: Path): Result[Unit, BootstrapError] = {
    val inAstDir = path.getParent == getAstDirectory(p)
    if (inAstDir && path.getFileName.toString == "0phases.txt") {
      return Ok(())
    }
    if (inAstDir && FileOps.checkExt(path, Flix.IrFileExtension)) {
      return Ok(())
    }

    Err(BootstrapError.FileError(s"Unexpected file '${p.relativize(path)}'. Refusing to run 'clean'."))
  }

  /**
    * Returns `Err` if `path` is not a file that could be produced by `build-jar`, `build-fatjar`, or
    * `build-pkg` in the project at `p`.
    *
    * Any jar and any package in the artifact directory is accepted, not only the ones the project
    * builds now: the jar is named after the project directory, which may have been renamed, and
    * older versions of Flix named the package after it too.
    */
  private def isValidArtifactFile(path: Path, p: Path): Result[Unit, BootstrapError] = {
    val inArtifactDir = path.getParent == getArtifactDirectory(p)
    if (inArtifactDir && path.getFileName.toString == FLIX_TOML) {
      return Ok(())
    }
    if (inArtifactDir && isJarFile(path)) {
      return Ok(())
    }
    if (inArtifactDir && isPkgFile(path)) {
      return Ok(())
    }

    Err(BootstrapError.FileError(s"Unexpected file '${p.relativize(path)}'. Refusing to run 'clean'."))
  }

  /** The class file extension. Does not contain leading '.' */
  private val EXT_CLASS: String = "class"

  /** The flix file extension. Does not contain leading '.' */
  private val EXT_FLIX: String = "flix"

  /** The flix package file extension. Does not contain leading '.' */
  val EXT_FPKG: String = "fpkg"

  /** The jar file extension. Does not contain leading '.' */
  private val EXT_JAR: String = "jar"

  /** The toml file extension. Does not contain leading '.' */
  val EXT_TOML: String = "toml"

  /** The manifest / flix toml file name. */
  val FLIX_TOML: String = s"flix.$EXT_TOML"

  /**
    * The package file name.
    *
    * A constant, like [[FLIX_TOML]]: the two assets of a release are found at addresses that
    * follow from the repository and the version alone, without reading anything.
    */
  val PACKAGE_FPKG: String = s"package.$EXT_FPKG"

  /** The lock file name. */
  val PACKAGES_LOCK: String = "packages.lock"

  /** The effect lock file name. */
  val EFFECTS_LOCK: String = "effects.lock"

  /** The license file name. */
  private val LICENSE: String = "LICENSE.md"

  /** The readme file name. */
  private val README: String = "README.md"

  /** The build-and-test GitHub Actions workflow file name. */
  private val BUILD_AND_TEST_WORKFLOW: String = "build-and-test.yaml"

  /**
    * The relative path to the GitHub Actions workflows directory as a string.
    *
    * N.B.: Use [[getWorkflowsDirectory]] if possible.
    */
  private val workflowsDirectoryRaw: String = ".github/workflows/"

  /**
    * Returns the path to the artifact directory relative to the given path `p`.
    */
  private def getArtifactDirectory(p: Path): Path = p.resolve(s"./$artifactDirectoryRaw").normalize()

  /**
    * The relative path to the artifact directory as a string.
    *
    * N.B.: Use [[getArtifactDirectory]] if possible.
    */
  private val artifactDirectoryRaw: String = "artifact/"

  /**
    * Returns the path to the library directory relative to the given path `p`.
    */
  def getLibraryDirectory(p: Path): Path = p.resolve(s"./$libDirectoryRaw").normalize()

  /**
    * The relative path to the library directory as a string.
    *
    * N.B.: Use [[getLibraryDirectory]] if possible.
    */
  private val libDirectoryRaw: String = "lib/"

  /**
    * Returns the path to the source directory relative to the given path `p`.
    */
  private def getSourceDirectory(p: Path): Path = p.resolve("./src/").normalize()

  /**
    * Returns the path to the test directory relative to the given path `p`.
    */
  private def getTestDirectory(p: Path): Path = p.resolve("./test/").normalize()

  /**
    * Returns the path to the build directory relative to the given path `p`.
    */
  private def getBuildDirectory(p: Path): Path = p.resolve(s"./$buildDirectoryRaw").normalize()

  /**
    * The relative path to the build directory as a string.
    *
    * N.B.: Use [[getBuildDirectory]] if possible.
    */
  private val buildDirectoryRaw: String = "build/"

  /**
    * Returns the directory of the output .class-files relative to the given path `p`.
    */
  private def getClassDirectory(p: Path): Path = getBuildDirectory(p).resolve("./class/").normalize()

  /**
    * Returns the directory of the generated documentation files relative to the given path `p`.
    */
  def getDocumentationDirectory(p: Path): Path = getBuildDirectory(p).resolve("./doc/").normalize()

  /**
    * Returns the directory of the pretty printed ASTs (see `--Xprint-phases`) relative to the given path `p`.
    */
  private def getAstDirectory(p: Path): Path = p.resolve(CompilerConstants.AstDirectory).normalize()

  /**
    * Returns the path to the artifact directory relative to the given path `p`.
    */
  private def getResourcesDirectory(p: Path): Path = p.resolve("./resources/").normalize()

  /**
    * Returns the path to the `effects.lock` relative to the given path `p`.
    */
  private def getEffectLockFile(p: Path): Path = p.resolve(EFFECTS_LOCK).normalize()

  /**
    * Returns the path to the LICENSE file relative to the given path `p`.
    */
  private def getLicenseFile(p: Path): Path = p.resolve(s"./$LICENSE").normalize()

  /**
    * Returns the path to the README file relative to the given path `p`.
    */
  private def getReadmeFile(p: Path): Path = p.resolve(s"./$README").normalize()

  /**
    * Returns the path to the GitHub Actions workflows directory relative to the given path `p`.
    */
  private def getWorkflowsDirectory(p: Path): Path = p.resolve(s"./$workflowsDirectoryRaw").normalize()

  /**
    * Returns the path to the build-and-test workflow file relative to the given path `p`.
    */
  private def getBuildAndTestWorkflowFile(p: Path): Path = getWorkflowsDirectory(p).resolve(s"./$BUILD_AND_TEST_WORKFLOW").normalize()

  /**
    * Returns the path to the main source file relative to the given path `p`.
    */
  private def getMainSourceFile(p: Path): Path = getSourceDirectory(p).resolve("./Main.flix").normalize()

  /**
    * Returns the path to the main test file relative to the given path `p`.
    */
  private def getMainTestFile(p: Path): Path = getTestDirectory(p).resolve("./TestMain.flix").normalize()

  /**
    * Returns the path to the Manifest file relative to the given path `p`.
    */
  private def getManifestFile(p: Path): Path = p.resolve(s"./$FLIX_TOML").normalize()

  /**
    * Returns the path to the lock file relative to the given path `p`.
    */
  private def getLockFile(p: Path): Path = p.resolve(s"./$PACKAGES_LOCK").normalize()

  /**
    * Returns the path to the .gitignore file relative to the given path `p`.
    */
  private def getGitIgnoreFile(p: Path): Path = p.resolve("./.gitignore").normalize()

  /**
    * Returns the path to the jar file based on the given path `p`.
    */
  private def getJarFile(p: Path): Path = getArtifactDirectory(p).resolve(getPackageName(p) + s".$EXT_JAR").normalize()

  /**
    * Returns the package name based on the given path `p`.
    */
  private def getPackageName(p: Path): String = p.toAbsolutePath.normalize().getFileName.toString

  /**
    * Returns the path to the pkg file based on the given path `p`.
    */
  private def getPkgFile(p: Path): Path =
    getArtifactDirectory(p).resolve(PACKAGE_FPKG).normalize()

  /**
    * Returns `true` if the given path `p` is a jar-file.
    */
  private def isJarFile(p: Path): Boolean = p.normalize().getFileName.toString.endsWith(s".$EXT_JAR") && FileOps.isZipArchive(p)

  /**
    * Returns `true` if the given path `p` is a fpkg-file.
    */
  private def isPkgFile(p: Path): Boolean = p.normalize().getFileName.toString.endsWith(s".$EXT_FPKG") && FileOps.isZipArchive(p)

  /**
    * Creates a new Bootstrap object and initializes it.
    * If a `flix.toml` file exists, parses that to a Manifest and
    * downloads all required files. Otherwise, checks the /lib directory
    * to see what dependencies are already downloaded. Also finds
    * all .flix source files.
    * Then returns the initialized Bootstrap object or an error.
    */
  def bootstrap(path: Path, token: Option[String])(implicit formatter: Formatter, out: PrintStream): Result[Bootstrap, BootstrapError] = {
    //
    // Determine the mode: If `path/flix.toml` exists then "project" mode else "directory mode".
    //
    val bootstrap = new Bootstrap(path, token)
    val tomlPath = getManifestFile(path)
    if (Files.exists(tomlPath)) {
      out.println(s"Found '${formatter.blue(FLIX_TOML)}'. Checking dependencies...")
      bootstrap.projectMode().map(_ => bootstrap)
    } else {
      out.println(s"""No '${formatter.blue(FLIX_TOML)}'. Will load source files from '${formatter.blue(s"*.$EXT_FLIX")}', '${formatter.blue("src/**")}', and '${formatter.blue("test/**")}'.""")
      bootstrap.directoryMode().map(_ => bootstrap)
    }
  }
}

class Bootstrap(val projectPath: Path, token: Option[String]) {

  // -- Fields Section --

  // The `flix.toml` manifest if in project mode, otherwise `None`
  private var optManifest: Option[Manifest] = None

  // The version that every Flix package of the project is built at. Replaced as a whole whenever
  // the dependencies are resolved.
  private var builtVersions: Map[PackageId, SemVer] = Map.empty

  // The source files, packages, and JARs of the project. Replaced as a whole whenever the project is scanned.
  private var files: ProjectFiles = ProjectFiles(Nil, Nil, Nil)

  // The file watcher, if active (used by the REPL shell).
  private var fileWatcher: Option[FileWatcher] = None

  // -- Initialization Section --

  /**
    * Parses `flix.toml` to a Manifest and downloads all required files.
    * The project files are then the source files on disk together with the installed dependencies.
    */
  private def projectMode()(implicit formatter: Formatter, out: PrintStream): Result[Unit, BootstrapError] = {
    val tomlPath = Bootstrap.getManifestFile(projectPath)
    for {
      manifest <- parseManifest(tomlPath)
      _ <- checkFlixVersion(manifest, tomlPath)
      // Read before anything is resolved, so that every downloaded file can be checked against it
      // as it lands, rather than once it has already been parsed or compiled.
      lockfile <- readLockFile()
      deps <- resolveFlixDependencies(manifest, lockfile)
      installed <- installDependencies(deps, lockfile)
    } yield {
      val (pkgs, jars) = installed
      builtVersions = FlixPackageManager.builtVersions(deps)
      files = ProjectFiles(scanSources(), pkgs, jars)
    }
  }

  /**
    * Parses and returns the manifest at `tomlPath`.
    */
  private def parseManifest(tomlPath: Path): Result[Manifest, BootstrapError] = {
    ManifestParser.parse(tomlPath) match {
      case Ok(manifest) =>
        optManifest = Some(manifest)
        Ok(manifest)
      case Err(e) =>
        Err(BootstrapError.ManifestParseError(e))
    }
  }

  /**
    * Checks that the current version of Flix is new enough to build the project described
    * by `manifest`, which was read from `tomlPath`.
    *
    * Returns an error if the current version of Flix is older than the version required by
    * the manifest. A manifest that requires an older version of Flix is accepted.
    */
  private def checkFlixVersion(manifest: Manifest, tomlPath: Path): Result[Unit, BootstrapError] = {
    val required = manifest.flix
    val current = SemVer.ofVersion(Version.CurrentVersion)
    if (current < required)
      Err(BootstrapError.FlixVersionTooOld(tomlPath, required, current))
    else
      Ok(())
  }

  /**
    * Returns flix manifests of all dependencies of `manifest`. This includes transitive dependencies.
    * Requires network access.
    */
  private def resolveFlixDependencies(manifest: Manifest, lockfile: Lockfile)(implicit formatter: Formatter, out: PrintStream): Result[FlixPackageManager.SecureResolution, BootstrapError] = {
    FlixPackageManager.resolve(manifest, projectPath, token, lockfile) match {
      case Err(e) => Err(BootstrapError.FlixPackageError(e))
      case Ok(resolution) =>
        // Every package must be one this version of Flix can build, before anything is installed.
        // The project's own manifest is checked when it is read, and a package is checked here,
        // once it is known which version of it is built: a package can be built at a version that
        // no manifest the user has seen asks for, and that version can require a newer Flix than
        // the one declared.
        val graphErrors = FlixPackageManager.checkFlixVersions(resolution, SemVer.ofVersion(Version.CurrentVersion))
        if (graphErrors.nonEmpty) {
          Err(toBootstrapError(graphErrors))
        } else {
          val securityMap = FlixPackageManager.resolveSecurityLevels(resolution)
          val securityErrors = FlixPackageManager.checkSecurity(securityMap)
          if (securityErrors.isEmpty) {
            Ok(securityMap)
          } else {
            Err(toBootstrapError(securityErrors))
          }
        }
    }
  }

  /**
    * Returns the given non-empty list of package errors as a single [[BootstrapError]].
    */
  private def toBootstrapError(errors: List[PackageError])(implicit formatter: Formatter): BootstrapError =
    BootstrapError.GeneralError(errors.map(_.message(formatter)).mkString(System.lineSeparator()))

  /**
    * Downloads and installs all `.fpkg` and `.jar` (maven and urls) dependencies of `resolution`
    * into the `lib/`, `lib/cache`, and `lib/external` directories, respectively.
    * Requires network access.
    *
    * Returns the installed packages with their security contexts, and the installed JARs
    * (Maven dependencies from `lib/cache/` before URL dependencies from `lib/external/`).
    */
  private def installDependencies(resolution: FlixPackageManager.SecureResolution, lockfile: Lockfile)(implicit formatter: Formatter, out: PrintStream): Result[(List[InstalledPackage], List[Path]), BootstrapError] = {
    for {
      installation <- installFlixDependencies(resolution, lockfile)
      mavenJars <- installMavenDependencies(resolution.manifests)
      externalJars <- installJarDependencies(resolution.manifests)
      // Written last, so that a failure part way through leaves the lock file of the previous
      // build rather than one that records a resolution that was never fully installed.
      _ <- writeLockFile(installation.lockfile)
    } yield {
      out.println("Dependency resolution completed.")
      (installation.packages, mavenJars ::: externalJars)
    }
  }

  /**
    * Returns the `packages.lock` file of the project, or an empty lock file if it has none.
    *
    * A project with no lock file is one that has never been built by a version of Flix that
    * writes one. Nothing is known about its dependencies yet, so nothing is checked, and the
    * lock file that this build writes is what later builds are checked against.
    */
  private def readLockFile(): Result[Lockfile, BootstrapError] = {
    val lockPath = Bootstrap.getLockFile(projectPath)
    if (!Files.exists(lockPath)) {
      Ok(Lockfile(Map.empty))
    } else {
      LockfileParser.parse(lockPath) match {
        case Ok(lockfile) => Ok(lockfile)
        case Err(e) => Err(BootstrapError.LockParseError(e))
      }
    }
  }

  /**
    * Writes `lockfile` to the `packages.lock` file of the project.
    *
    * The file is written to a temporary file in the project directory and then moved into place,
    * so that a build which is interrupted part way through leaves either the previous lock file
    * or the new one, and never half of either.
    */
  private def writeLockFile(lockfile: Lockfile): Result[Unit, BootstrapError] = {
    val lockPath = Bootstrap.getLockFile(projectPath)
    try {
      val tmpPath = Files.createTempFile(lockPath.getParent, PACKAGES_LOCK, ".tmp")
      try {
        Files.writeString(tmpPath, Lockfile.format(lockfile))
        Files.move(tmpPath, lockPath, StandardCopyOption.REPLACE_EXISTING, StandardCopyOption.ATOMIC_MOVE)
      } catch {
        case e: IOException =>
          // Leave no temporary file behind. A failure to remove it means the filesystem is in an
          // unexpected state, but it must not replace the error that actually stopped the write.
          try {
            Files.deleteIfExists(tmpPath)
          } catch {
            case e2: IOException => e.addSuppressed(e2)
          }
          throw e
      }
      Ok(())
    } catch {
      case e: IOException => Err(BootstrapError.FileError(s"Unable to write '$PACKAGES_LOCK': ${e.getMessage}"))
    }
  }

  /**
    * Downloads and installs all `.fpkg` dependencies defined by `dependencyManifests` into the `lib/` directory.
    * Requires network access.
    * Returns the installed packages together with the lock file that records them.
    */
  private def installFlixDependencies(resolution: FlixPackageManager.SecureResolution, lockfile: Lockfile)(implicit formatter: Formatter, out: PrintStream): Result[FlixPackageManager.Installation, BootstrapError] = {
    FlixPackageManager.installAll(resolution, projectPath, token, lockfile) match {
      case Ok(installation) => Ok(installation)
      case Err(e) => Err(BootstrapError.FlixPackageError(e))
    }
  }

  /**
    * Downloads and installs all `.jar` dependencies defined by `dependencyManifests` into the `lib/cache/` directory.
    * Requires network access.
    * Returns the paths to the installed dependencies.
    */
  private def installMavenDependencies(dependencyManifests: List[Manifest])(implicit formatter: Formatter, out: PrintStream): Result[List[Path], BootstrapError] = {
    MavenPackageManager.installAll(dependencyManifests, projectPath) match {
      case Ok(paths) => Ok(paths)
      case Err(e) => Err(BootstrapError.MavenPackageError(e))
    }
  }

  /**
    * Downloads and installs all `.jar` dependencies defined by `dependencyManifests` into the `lib/external/` directory.
    * Requires network access.
    * Returns the paths to the installed dependencies.
    */
  private def installJarDependencies(dependencyManifests: List[Manifest])(implicit out: PrintStream): Result[List[Path], BootstrapError] = {
    JarPackageManager.installAll(dependencyManifests, projectPath, token) match {
      case Ok(paths) => Ok(paths)
      case Err(e) => Err(BootstrapError.JarPackageError(e))
    }
  }

  /**
    * Scans the project directory for source files.
    *
    * Without a `flix.toml` the project has no dependencies: packages and JARs are loaded only
    * when a manifest declares them, so the `lib/` directory is not scanned.
    */
  private def directoryMode(): Result[Unit, BootstrapError] = {
    files = ProjectFiles(scanSources(), Nil, Nil)
    Result.Ok(())
  }

  /**
    * Returns all `.flix` files in the project directory, `src/`, and `test/`.
    */
  private def scanSources(): List[Path] = {
    val filesHere = FileOps.getFlixFilesIn(projectPath, 1)
    val filesSrc = FileOps.getFlixFilesIn(Bootstrap.getSourceDirectory(projectPath), Int.MaxValue)
    val filesTest = FileOps.getFlixFilesIn(Bootstrap.getTestDirectory(projectPath), Int.MaxValue)
    filesHere ::: filesSrc ::: filesTest
  }

  // -- File Watching Section --

  /**
    * Starts a file system watcher that monitors the project directories for changes.
    * When active, [[applyFileChanges]] drains the watcher events.
    */
  def startWatching(): Unit = {
    val fw = new FileWatcher()
    fw.watchShallow(projectPath)
    // Register these as recursive roots even if they don't exist yet.
    // The watcher will automatically pick them up when they are created.
    fw.watchRecursively(Bootstrap.getSourceDirectory(projectPath))
    fw.watchRecursively(Bootstrap.getTestDirectory(projectPath))
    fw.watchRecursively(Bootstrap.getLibraryDirectory(projectPath))
    fw.start()
    fileWatcher = Some(fw)
  }

  /**
    * Stops the file system watcher, if active.
    */
  def stopWatching(): Unit = {
    fileWatcher.foreach(_.stop())
    fileWatcher = None
  }

  /**
    * Applies any pending changes to the source files to the Flix instance by draining the events
    * of the file watcher. Does nothing if the watcher is not active.
    *
    * Returns `true` if a package or JAR was added, modified, or deleted. Such a change cannot be
    * applied to `flix`, whose packages and JARs are fixed: the caller must close `flix` and
    * construct a new instance with [[mkFlix]], which picks up the current packages and JARs.
    */
  def applyFileChanges(flix: Flix): Boolean = fileWatcher match {
    case Some(fw) => applyWatcherEvents(fw.drain(), flix)
    case None => false
  }

  /**
    * Applies file watcher events for source files to the Flix instance and updates [[files]].
    * Returns `true` if a package or JAR was added, modified, or deleted.
    *
    * A package or JAR that appeared or disappeared triggers a re-scan of the project, so that
    * the next [[mkFlix]] uses the current packages and JARs.
    *
    * On overflow, events may have been lost: the project is re-scanned and `true` is returned.
    */
  private def applyWatcherEvents(events: List[FileWatcher.WatchEvent], flix: Flix): Boolean = {
    import FileWatcher.WatchEvent.*

    if (events.exists(_ == Overflow)) {
      // Overflow occurred: re-scan the project. The caller must construct a new instance.
      files = rescan()
      return true
    }

    // The source files after applying the events.
    var sources = files.sources
    // Whether the source files must be re-scanned, e.g. after a directory was deleted.
    var rescanSources = false
    // Whether a dependency of the project was modified in place or removed.
    var dependencyChanged = false
    for (event <- events) event match {
      case Created(path) =>
        if (FileOps.checkExt(path, EXT_FLIX)) {
          sources = path :: sources
          flix.addFile(path, SecurityContext.Unrestricted)
        }
      // A package or JAR that appears on disk is ignored: the dependencies are those the manifest declares.

      case Modified(path) =>
        if (FileOps.checkExt(path, EXT_FLIX)) {
          flix.addFile(path, SecurityContext.Unrestricted)
        } else if (files.isDependency(path)) {
          dependencyChanged = true
        }

      case Deleted(path) =>
        if (path.getFileName.toString.endsWith(s".$EXT_FLIX")) {
          sources = sources.filterNot(_ == path)
          flix.remFile(path)
        } else if (files.isDependency(path)) {
          // A declared dependency was removed from disk. The caller must construct a new instance,
          // so that the missing file is reported the next time the project is compiled.
          dependencyChanged = true
        } else if (!isDependencyFile(path)) {
          // No recognized file extension — likely a directory deletion.
          // Remove all tracked source files that were children of this path and re-scan the sources.
          val deletedFlix = sources.filter(_.startsWith(path))
          sources = sources.filterNot(_.startsWith(path))
          for (p <- deletedFlix) flix.remFile(p)
          rescanSources = true
        }

      case Overflow => // already handled above
    }

    files = if (rescanSources) rescan() else files.copy(sources = sources)
    dependencyChanged
  }

  /**
    * Returns `true` if `path` is named like a package or JAR file.
    */
  private def isDependencyFile(path: Path): Boolean = {
    val name = path.getFileName.toString
    name.endsWith(s".$EXT_FPKG") || name.endsWith(s".$EXT_JAR")
  }

  /**
    * Re-scans the source files of the project, keeping its dependencies.
    *
    * The dependencies are those the manifest declares, and they are fixed for the lifetime of
    * this instance.
    */
  private def rescan(): ProjectFiles = files.copy(sources = scanSources())

  // -- Flix Instance Section --

  /**
    * Returns the files of this project: its source files, packages, and JARs.
    */
  def projectFiles: ProjectFiles = files

  /**
    * Returns a new Flix instance with the source files, packages, and JARs of this project.
    *
    * The packages and JARs are fixed for the lifetime of the instance. Later changes to the
    * source files are picked up by [[applyFileChanges]].
    */
  def mkFlix(options: Options, formatter: Formatter): Flix = {
    val flix = new Flix(pkgs = files.pkgs, jars = files.jars, mounts = optManifest.map(_.mounts).getOrElse(Map.empty))
    flix.setOptions(options)
    flix.setFormatter(formatter)
    for (path <- files.sources) {
      flix.addFile(path, SecurityContext.Unrestricted)
    }
    flix
  }

  // -- Check and Build Section --

  /**
    * Type checks the source files for the project.
    */
  def check(flix: Flix): Result[Unit, BootstrapError] = {
    typeCheck(flix).map(_ => ())
  }

  /**
    * Type checks the source files for the project.
    */
  private def typeCheck(flix: Flix): Result[TypedAst.Root, BootstrapError] = {
    val (optRoot, errors) = flix.check()
    flix.finish()
    if (errors.isEmpty) {
      Ok(optRoot.get)
    } else {
      Err(BootstrapError.GeneralError(CompilationMessage.formatAll(errors)(flix.getFormatter, optRoot)))
    }
  }

  /**
    * Builds (compiles) the source files for the project.
    *
    * No class files (or other files) are written to the file system.
    */
  def build(flix: Flix): Result[CompilationResult, BootstrapError] =
    compileProject(flix, Build.Development)

  /**
    * Compiles the source files for the project.
    *
    * The generated classes are not loaded into the JVM (see [[JvmLoader.load]]).
    */
  private def compileProject(flix: Flix, build: Build): Result[CompilationResult, BootstrapError] = {
    // We disable incremental compilation to ensure a clean compile.
    val newOptions = flix.options.copy(build = build, incremental = false)
    flix.setOptions(newOptions)

    // We also clear any cached ASTs.
    flix.clearCaches()

    compile(flix)
  }

  /**
    * Runs the compile function on the `flix` object.
    * It is up to the caller to set the appropriate options on `flix`.
    */
  private def compile(flix: Flix): Result[CompilationResult, BootstrapError] = {
    val (optRoot, errors) = flix.check()
    if (errors.isEmpty) {
      Ok(flix.codeGen(optRoot.get))
    } else {
      Err(BootstrapError.GeneralError(CompilationMessage.formatAll(errors)(flix.getFormatter, optRoot)))
    }
  }

  /**
    * Builds (compiles) the source files for the project in production mode and
    * writes the generated class files to the build directory.
    *
    * The class files of an earlier build are deleted first, but only once the project compiles.
    * The names of generated classes differ from build to build, so they would otherwise accumulate.
    */
  def buildClasses(flix: Flix): Result[Unit, BootstrapError] = {
    for {
      result <- compileProject(flix, Build.Production)
      _ <- Bootstrap.cleanClassDirectory(projectPath)
      _ <- writeClasses(result.getClasses)
    } yield {
      ()
    }
  }

  /**
    * Writes `classes` to the class directory of the project.
    *
    * For example, the class `Foo.Bar.Baz` is written to `build/class/Foo/Bar/Baz.class`.
    *
    * @see [[Bootstrap.getClassDirectory]]
    */
  private def writeClasses(classes: Map[ClassDesc, JvmClass]): Result[Unit, BootstrapError] = {
    val classDir = Bootstrap.getClassDirectory(projectPath)
    Result.traverse(classes.values.toList)(writeClass(classDir, _)).map(_ => ())
  }

  /**
    * Writes the given JVM class `clazz` to a sub path under the given `classDir`.
    *
    * The class file is written provided that its path either does not exist or is an empty file or a JVM class file.
    */
  private def writeClass(classDir: Path, clazz: JvmClass): Result[Unit, BootstrapError] = {
    // Compute the absolute path of the class file to write.
    val path = classDir.resolve(ClassDescs.classFileNameOf(clazz.name)).toAbsolutePath

    try {
      // Create all parent directories (in case they don't exist).
      Files.createDirectories(path.getParent)

      // Check if the file already exists.
      if (Files.exists(path)) {
        // Check that the file is a regular file.
        if (!Files.isRegularFile(path, LinkOption.NOFOLLOW_LINKS)) {
          return Err(BootstrapError.FileError(s"Unable to write to non-regular file: '$path'."))
        }

        // Check if the file is writable.
        if (!Files.isWritable(path)) {
          return Err(BootstrapError.FileError(s"Unable to write to read-only file: '$path'."))
        }

        // Check that the file is empty or a class file.
        if (!(FileOps.isEmpty(path) || FileOps.isClassFile(path))) {
          return Err(BootstrapError.FileError(s"Refusing to overwrite non-empty, non-class file: '$path'."))
        }
      }

      // Write the bytecode.
      Files.write(path, clazz.bytecode)
      Ok(())
    } catch {
      case ex: IOException => Err(BootstrapError.FileError(s"Unable to write to path '$path': ${ex.getMessage}"))
    }
  }

  /**
    * Builds a jar package for the project.
    */
  def buildJar(flix: Flix): Result[Unit, BootstrapError] = {
    val jarFile = Bootstrap.getJarFile(projectPath)
    for {
      _ <- configureJarOutput(flix)
      result <- compile(flix)
      _ <- validateJarFile(jarFile)
      contents = (zip: ZipOutputStream) => {
        addClassesToZip(result.getClasses, zip)
        addResourcesFromDirToZip(Bootstrap.getResourcesDirectory(projectPath), zip)
      }
      _ <- createJar(jarFile, contents)
    } yield {
      ()
    }
  }

  /**
    * Configures `flix` to compile in production mode for jar output.
    *
    * The generated classes are kept in memory only (they are not loaded into the JVM).
    * Instead they are packed directly into the jar file by [[addClassesToZip]].
    *
    * @see [[Build.Production]]
    */
  private def configureJarOutput(flix: Flix): Result[Unit, BootstrapError] = {
    val newOptions = flix.options.copy(build = Build.Production)
    flix.setOptions(newOptions)
    Ok(())
  }

  /**
    * Returns `Ok(())` if `jarFile` exists and is a readable jar file (a zip archive).
    * If `jarFile` does not exist, it also returns `Ok(())`.
    *
    * @see [[Bootstrap.isJarFile]]
    */
  private def validateJarFile(jarFile: Path): Result[Unit, BootstrapError] = {
    if (Files.exists(jarFile) && !Bootstrap.isJarFile(jarFile)) {
      return Err(BootstrapError.FileError(s"The path '${jarFile.toString}' exists and is not a jar-file."))
    }
    Ok(())
  }

  /**
    * Writes `contents` to the jar file located at `jar`.
    *
    * This function also adds a manifest to the jar file.
    *
    * Creates the jar file if it does not exist, and truncates it if it already exists.
    *
    * @see [[addManifestToZip]]
    */
  private def createJar(jar: Path, contents: ZipOutputStream => Unit): Result[Unit, BootstrapError.FileError] = {
    Files.createDirectories(jar.getParent.normalize())
    val contentsWithManifest = (zip: ZipOutputStream) => {
      addManifestToZip(zip)
      contents(zip)
    }
    Result.fromTry(Using(new ZipOutputStream(Files.newOutputStream(jar)))(contentsWithManifest))
      .mapErr(e => BootstrapError.FileError(e.getMessage))
  }

  /**
    * Adds a `META-INF/MANIFEST.MF` file to `zip`.
    */
  private def addManifestToZip(zip: ZipOutputStream): Unit = {
    val manifest =
      s"""Manifest-Version: 1.0
         |Main-Class: ${CompilerConstants.EntryPointClassName}
         |""".stripMargin

    FileOps.addToZip(zip, "META-INF/MANIFEST.MF", manifest.getBytes)
  }

  /**
    * Adds all `classes` to `zip`, writing the bytecode directly from memory.
    */
  private def addClassesToZip(classes: Map[ClassDesc, JvmClass], zip: ZipOutputStream): Unit = {
    // Add all classes.
    // Here we sort entries by their entry name to apply https://reproducible-builds.org/
    val entries = classes.values.map(clazz => (ClassDescs.classFileNameOf(clazz.name), clazz)).toList.sortBy(_._1)
    for ((entryName, clazz) <- entries) {
      FileOps.addToZip(zip, entryName, clazz.bytecode)
    }
  }

  /**
    * Adds all files in `dir` to `zip`.
    */
  private def addResourcesFromDirToZip(dir: Path, zip: ZipOutputStream): Unit = {
    // Add all resources, again sorting by relative file name
    val resources = FileOps.getFilesIn(dir, Int.MaxValue)
    for ((resource, fileNameWithSlashes) <- FileOps.sortPlatformIndependently(dir, resources)) {
      FileOps.addToZip(zip, fileNameWithSlashes, resource)
    }
  }

  /**
    * Builds a fatjar package for the project.
    *
    * The jars packed into it are the ones the dependencies of the project resolve to, and not every
    * jar in `lib/`: a jar left there by a dependency that was since removed or upgraded is not part
    * of the project, and must not shadow the classes of the jars that are.
    */
  def buildFatJar(flix: Flix): Result[Unit, BootstrapError] = {
    val jarFile = Bootstrap.getJarFile(projectPath)
    val jars = files.jars
    for {
      _ <- configureJarOutput(flix)
      result <- compile(flix)
      _ <- validateJarFile(jarFile)
      _ <- Result.traverse(jars)(validateJarFile)
      contents = (zip: ZipOutputStream) => {
        addClassesToZip(result.getClasses, zip)
        addResourcesFromDirToZip(Bootstrap.getResourcesDirectory(projectPath), zip)
        addJarsToZip(jars, zip)
      }
      _ <- createJar(jarFile, contents)
    } yield {
      ()
    }
  }

  /**
    * Adds the contents of `jars` to `zip`.
    *
    * Most of each dependency jar is copied verbatim — class files, ordinary resources
    * (native libraries, capability files, `.properties` files, ...), and library-specific
    * `META-INF/` resources such as JLine's `META-INF/jline/providers/` registry — with two
    * exceptions:
    *   - `META-INF/services/` service-provider files are *merged* across jars (rather than
    *     letting one jar's copy overwrite another's) so that `java.util.ServiceLoader` still
    *     finds every provider.
    *   - A small set of entries is dropped because copying them would be unsafe or useless:
    *       - `META-INF/MANIFEST.MF` would collide with (and clobber) the fat jar's own manifest.
    *       - Signature files (`.SF`, `.RSA`, `.DSA`, `.EC`, `SIG-` files) would no longer match
    *         the repacked contents, making the JVM reject the jar with a `SecurityException`.
    *       - `META-INF/INDEX.LIST` would reference jars that no longer exist.
    *       - `META-INF/versions/` multi-release classes would be inert (the fat jar manifest
    *         does not declare `Multi-Release: true`) and risk shadowing the base classes.
    *       - `module-info.class` cannot be merged: only one may live at the jar root.
    *
    * Duplicate entry paths across jars are de-duplicated (the first of `jars` wins) so that the
    * build does not abort with a `ZipException: duplicate entry`.
    */
  private def addJarsToZip(jars: List[Path], zip: ZipOutputStream): Unit = {
    val servicesPrefix = "META-INF/services/"
    val metaInfPrefix = "META-INF/"

    // Tracks entry names already written to `zip` so that an entry present in more than one
    // dependency jar is written only once (first jar wins) instead of throwing.
    val seen = mutable.Set.empty[String]

    // Accumulates merged `META-INF/services/*` files: service name -> ordered, de-duplicated provider lines.
    val services = mutable.LinkedHashMap.empty[String, List[String]]

    // Returns `true` for entries that must not be copied into the fat jar (see method doc).
    def isUnsafeEntry(name: String): Boolean = {
      // Signature files sit directly under META-INF/ (a single path segment after it).
      val rest = if (name.startsWith(metaInfPrefix)) name.substring(metaInfPrefix.length) else name
      val isSignatureFile = name.startsWith(metaInfPrefix) && !rest.contains("/") &&
        (rest.startsWith("SIG-") || rest.endsWith(".SF") || rest.endsWith(".RSA") ||
          rest.endsWith(".DSA") || rest.endsWith(".EC"))
      name.equals(s"module-info.$EXT_CLASS") ||
        name.equals("META-INF/MANIFEST.MF") ||
        name.equals("META-INF/INDEX.LIST") ||
        name.startsWith("META-INF/versions/") ||
        isSignatureFile
    }

    // Add jar dependencies.
    jars.foreach(dep => {
      // Extract the runtime contents of the dependency into the fat jar.
      Using(new ZipInputStream(Files.newInputStream(dep))) {
        zipIn =>
          var entry = zipIn.getNextEntry
          while (entry != null) {
            val name = entry.getName
            if (entry.isDirectory) {
              // Directory entries carry no content; the zip records them implicitly.
            } else if (name.startsWith(servicesPrefix)) {
              // Merge service-provider files rather than overwriting, so every provider survives.
              val lines = new String(zipIn.readAllBytes()).linesIterator
                .map(_.trim).filter(l => l.nonEmpty && !l.startsWith("#")).toList
              services(name) = (services.getOrElse(name, List.empty) ++ lines).distinct
            } else if (isUnsafeEntry(name)) {
              // Drop entries that are unsafe or useless in a fat jar (see method doc).
            } else if (seen.add(name)) {
              // Copy everything else — classes, resources, and library-specific META-INF
              // entries such as META-INF/jline/ — skipping paths taken by an earlier jar.
              FileOps.addToZip(zip, name, zipIn.readAllBytes())
            }
            entry = zipIn.getNextEntry
          }
      }
    })

    // Write the merged service-provider files.
    for ((name, providers) <- services) {
      FileOps.addToZip(zip, name, providers.mkString("\n").getBytes)
    }
  }

  /**
    * Builds a flix package for the project.
    *
    * The project is checked first: a package is never built from sources that do not compile, so
    * that its consumers never see errors its author could have fixed.
    */
  def buildPkg(flix: Flix)(implicit formatter: Formatter): Result[Unit, BootstrapError] = {

    // Check that there is a `flix.toml` file.
    if (!Files.exists(Bootstrap.getManifestFile(projectPath))) {
      return Result.Err(BootstrapError.FileError(s"Cannot create a Flix package without a `${formatter.red(FLIX_TOML)}` file."))
    }

    // Refuse to package sources that do not check.
    check(flix) match {
      case Ok(()) => // Continue
      case Err(e) => return Result.Err(e)
    }

    // Create the artifact directory, if it does not exist.
    Files.createDirectories(Bootstrap.getArtifactDirectory(projectPath))

    // The path to the fpkg file.
    val pkgFile = Bootstrap.getPkgFile(projectPath)

    // Check whether it is safe to write to the file.
    if (Files.exists(pkgFile) && !Bootstrap.isPkgFile(pkgFile)) {
      return Result.Err(BootstrapError.FileError(s"The path '${formatter.red(pkgFile.toString)}' exists and is not a $EXT_FPKG-file. Refusing to overwrite."))
    }

    // Copy the `flix.toml` to the artifact directory.
    Files.copy(Bootstrap.getManifestFile(projectPath), Bootstrap.getArtifactDirectory(projectPath).resolve(FLIX_TOML), StandardCopyOption.REPLACE_EXISTING)

    // Construct a new zip file.
    Using(new ZipOutputStream(Files.newOutputStream(pkgFile))) { zip =>
      // Add required resources.
      FileOps.addToZip(zip, FLIX_TOML, Bootstrap.getManifestFile(projectPath))
      FileOps.addToZip(zip, LICENSE, Bootstrap.getLicenseFile(projectPath))
      FileOps.addToZip(zip, README, Bootstrap.getReadmeFile(projectPath))

      // Add all source files.
      // Here we sort entries by relative file name to apply https://reproducible-builds.org/
      val srcFiles = FileOps.getFlixFilesIn(Bootstrap.getSourceDirectory(projectPath), Int.MaxValue)
      for ((sourceFile, fileNameWithSlashes) <- FileOps.sortPlatformIndependently(projectPath, srcFiles)) {
        FileOps.addToZip(zip, fileNameWithSlashes, sourceFile)
      }
    } match {
      case Success(()) => Result.Ok(())
      case Failure(e) => Result.Err(BootstrapError.FileError(e.getMessage))
    }
  }

  // -- Run and Test Section --

  /**
    * Runs the main function in flix package for the project.
    */
  def run(flix: Flix, args: Array[String]): Result[Unit, BootstrapError] = {
    for {
      compilationResult <- compileProject(flix, Build.Development)
    } yield {
      JvmLoader.load(compilationResult).main match {
        case None => ()
        case Some(main) => main(args)
      }
    }
  }

  /**
    * Runs all tests in the flix package for the project.
    */
  def test(flix: Flix): Result[Unit, BootstrapError] = {
    for {
      compilationResult <- compileProject(flix, Build.Development)
      res <- Tester.run(Nil, JvmLoader.load(compilationResult))(flix).mapErr(_ => BootstrapError.GeneralError("Tester Error"))
    } yield {
      res
    }
  }

  // -- Tooling Section --

  /**
    * Generates API documentation for the declarations that come from a source with the origin
    * `origin`: the project's own code, or the bundled library.
    */
  def doc(flix: Flix, origin: Origin): Result[Unit, BootstrapError] = {
    // The manifest describes the project, not the bundled library.
    val pkg = if (origin == Origin.Library) None else optManifest
    // Nor is the README about the bundled library.
    val readmeFile = Bootstrap.getReadmeFile(projectPath)
    val readme = if (origin == Origin.Library || !Files.isRegularFile(readmeFile)) None else FileOps.readString(readmeFile).toOption
    typeCheck(flix).map(HtmlDocumentor.run(_, origin, pkg, readme, Bootstrap.getDocumentationDirectory(projectPath)))
  }

  /**
    * Prints a report of every documentable item that comes from a source with the origin `origin`
    * and has no doc comment: one grep-able line per item, followed by a summary count. Prints
    * nothing if there are none.
    */
  def checkMissingDocs(flix: Flix, origin: Origin)(implicit out: PrintStream): Result[Unit, BootstrapError] = {
    typeCheck(flix).map { root =>
      val missing = MissingDoc.check(root, origin)
      if (missing.nonEmpty) {
        out.println(MissingDoc.format(missing, flix.getFormatter))
      }
    }
  }

  /**
    * Formats all source files in the project.
    */
  def format(flix: Flix): Result[Unit, BootstrapError] = {
    typeCheck(flix).map {
      case _ =>
        val syntaxTree = flix.getParsedAst
        LspFormatter.formatFiles(syntaxTree, files.sources)(flix)
    }
  }

  /**
    * Prints statistics about the source files of the project.
    */
  def stat(flix: Flix)(implicit out: PrintStream): Result[Unit, BootstrapError] = {
    typeCheck(flix).map { root =>
      val header = optManifest.map(m => s"${m.displayName} ${m.version}")
      out.println(Stat.format(header, Stat.compute(root)))
    }
  }

  // -- Effect Locking Section --

  /**
    * Returns `Ok(())` if the signatures that the 'effects.lock' file locks for `spec` are the
    * ones the dependencies declare, and every package that `spec` names is locked.
    *
    * `spec` names the package to check, as it does for [[lockEffects]]: a package identifier
    * without a version, e.g. `flix/museum-clerk` or `github:flix/museum-clerk`, which must be one
    * the project declares. Checking no package in particular checks every dependency the project
    * declares.
    *
    * A package is checked on its own, so that a package whose signatures have drifted does not
    * stand in the way of checking another.
    */
  def checkEffects(flix: Flix, spec: Option[String])(implicit out: PrintStream): Result[Unit, BootstrapError] = {
    val manifest = optManifest match {
      case Some(m) => m
      case None => return Err(BootstrapError.FileError(s"No '$FLIX_TOML' found. Refusing to run 'eff-check'"))
    }

    val targets = targetsOf("eff-check", spec, manifest) match {
      case Ok(ts) => ts
      case Err(e) => return Err(e)
    }

    FileOps.exists(Bootstrap.getEffectLockFile(projectPath)) match {
      case Err(e) => return Err(BootstrapError.FileError(s"IO error: ${e.getMessage}"))
      case Ok(false) => return Err(BootstrapError.FileError("No 'effects.lock' file found. Unable to run 'eff-check'."))
      case Ok(true) => ()
    }

    for {
      // Read before the program is type checked, so that an unreadable file is reported before
      // the work of compiling the project is done.
      lockfile <- EffectLockfileParser.parse(Bootstrap.getEffectLockFile(projectPath)).mapErr(BootstrapError.EffectLockParseError.apply)
      root <- typeCheck(flix)
      errors <- reportChangedSignatures(lockfile, root, targets, flix.getFormatter)
    } yield {
      errors
    }
  }

  /**
    * Returns the packages that `spec` names, which is what 'eff-lock' and 'eff-check' act on.
    *
    * `spec` is a package identifier, e.g. `flix/museum-clerk` or `github:flix/museum-clerk`. It
    * carries no version: a package is installed at one version, so there is nothing to choose
    * between. It must be one that `manifest` declares: a package that is reached through another
    * dependency is not one the project can call, see [[EffectLock.lock]], so it is not one the
    * project locks. Naming no package names every dependency that `manifest` declares.
    *
    * `command` is the command `spec` was given to, 'eff-lock' or 'eff-check', and is named if
    * `spec` is refused.
    */
  private def targetsOf(command: String, spec: Option[String], manifest: Manifest): Result[Set[PackageId], BootstrapError] = spec match {
    case None => Ok(manifest.flixDependencies.map(dep => dep.id).toSet)
    case Some(s) => PackageSpec.mkPackageSpec(s) match {
      case Some(pkg) if pkg.version.isDefined => Err(BootstrapError.UnexpectedVersion(command, pkg.id))
      case Some(pkg) => Bootstrap.findDeclared(manifest, pkg.id).map(dep => Set(dep.id))
      case None => Err(BootstrapError.IllegalPackageSpec(s))
    }
  }

  /**
    * Helper function for [[checkEffects]] to be used in for comprehension.
    *
    * Returns `Ok(())` if every locked signature that is still declared is the one that was
    * locked and every target that declares something publicly is locked, and says how many
    * signatures were compared.
    * Returns `Err(BootstrapError.SignaturesChangedError(changes))` if a signature has changed.
    * Returns `Err(BootstrapError.PackagesNotLocked(ids))` if none has, but a target is not locked.
    *
    * A changed signature is reported before an unlocked package: the cure for the latter is to
    * lock, and locking every package would record the change unseen.
    */
  private def reportChangedSignatures(lockfile: EffectLockfile, root: TypedAst.Root, targets: Set[PackageId], f: Formatter)(implicit out: PrintStream): Result[Unit, BootstrapError] = {
    EffectLock.check(lockfile, root, targets) match {
      case EffectLock.CheckResult(_, changes@(_ :: _)) => Err(BootstrapError.SignaturesChangedError(changes))
      case EffectLock.CheckResult(compared, Nil) =>
        EffectLock.unlocked(lockfile, root, targets) match {
          case Nil =>
            val checked = EffectLockfile(lockfile.packages.filter { case (id, _) => targets.contains(id) })
            out.println(fmtChecked(compared, checked, f))
            Ok(())
          case ids => Err(BootstrapError.PackagesNotLocked(ids))
        }
    }
  }

  /**
    * Returns what a check that found no change is to say, when `compared` of the signatures that
    * `lockfile` records were compared, e.g.
    * `Checked 154 signatures of 'github:flix/extras'. Nothing has changed.`.
    *
    * A locked declaration that is no longer declared is not compared, so when fewer signatures
    * were compared than are locked, both counts are given. A check that compared nothing found no
    * change only because it did not look, so it says that instead, and not in the colour of
    * success.
    */
  private def fmtChecked(compared: Int, lockfile: EffectLockfile, f: Formatter): String = {
    val locked = lockfile.packages.values.map(locked => locked.defs.size + locked.sigs.size).sum
    if (locked == 0) {
      return f.green("Nothing to check: no signature is locked.")
    }
    val packages = fmtPackages(lockfile.packages.keys.toList.sorted)
    if (compared == 0) {
      f.yellow(s"Checked 0 of ${fmtSignatures(locked)} of $packages. None is still declared.")
    } else if (compared < locked) {
      f.green(s"Checked $compared of ${fmtSignatures(locked)} of $packages. Nothing has changed.")
    } else {
      f.green(s"Checked ${fmtSignatures(locked)} of $packages. Nothing has changed.")
    }
  }

  /**
    * Returns what `lockfile` records, e.g. `154 signatures of 'github:flix/extras'`, or `None` if
    * it records nothing.
    */
  private def fmtLocked(lockfile: EffectLockfile): Option[String] = {
    val n = lockfile.packages.values.map(locked => locked.defs.size + locked.sigs.size).sum
    lockfile.packages.keys.toList.sorted match {
      case Nil => None
      case ids => Some(s"${fmtSignatures(n)} of ${fmtPackages(ids)}")
    }
  }

  /**
    * Returns `n` as a count of signatures, e.g. `1 signature` or `154 signatures`.
    */
  private def fmtSignatures(n: Int): String = if (n == 1) "1 signature" else s"$n signatures"

  /**
    * Returns `ids` as a message names them: the one package when there is one, e.g.
    * `'github:flix/extras'`, and otherwise how many there are, e.g. `2 packages`.
    */
  private def fmtPackages(ids: List[PackageId]): String = ids match {
    case id :: Nil => s"'$id'"
    case _ => s"${ids.length} packages"
  }

  /**
    * Type checks the program and locks the public defs and sigs of `spec`, writing them to the
    * 'effects.lock' file.
    *
    * `spec` is a package identifier, e.g. `flix/museum-clerk` or `github:flix/museum-clerk`. It
    * carries no version: a package is installed at one version, so there is nothing to choose
    * between. The package must be one the project declares.
    *
    * A package is locked on its own: what `spec` locks replaces what was locked for that package
    * and leaves every other package of the file as it was, including the entry of a package the
    * project no longer declares. Locking no package in particular locks every dependency the
    * project declares, and the file is then written as a whole, so that such an entry is dropped.
    * A check ignores the entry either way, since it checks only what the project declares.
    *
    * If the program does not type check, then effect locking is aborted without touching the file system.
    */
  def lockEffects(flix: Flix, spec: Option[String])(implicit out: PrintStream): Result[Unit, BootstrapError] = {
    val manifest = optManifest match {
      case Some(m) => m
      case None => return Err(BootstrapError.FileError(s"No '$FLIX_TOML' found. Refusing to run 'eff-lock'"))
    }

    val targets = targetsOf("eff-lock", spec, manifest) match {
      case Ok(ts) => ts
      case Err(e) => return Err(e)
    }

    for {
      // Read before the program is type checked, so that an unreadable file is reported before the
      // work of compiling the project is done.
      previous <- readEffectLockFile(merge = spec.isDefined)
      root <- typeCheck(flix)
    } yield {
      val locking = EffectLock.lock(root, targets)
      val locked = EffectLockfile(previous.packages ++ locking.packages)
      // N.B.: Do not use FileOps.writeTOML, since the lock file is formatted by Flix itself.
      FileOps.writeString(Bootstrap.getEffectLockFile(projectPath), EffectLockfile.format(locked))
      fmtLocked(locking) match {
        case None => out.println(flix.getFormatter.green("Locked nothing: no package declares a public signature."))
        case Some(what) => out.println(flix.getFormatter.green(s"Locked $what."))
      }
    }
  }

  /**
    * Returns the packages the 'effects.lock' file locks, if what it locks is to be merged into.
    *
    * The file is merged into when one package is locked, because the packages that are not being
    * locked must stay as they are. It is not merged into when every package is locked, because
    * each one is then written anew.
    *
    * A file that cannot be read is an error rather than one to overwrite: it may hold the lock of
    * a package that is not being locked, and overwriting it would drop that lock silently.
    */
  private def readEffectLockFile(merge: Boolean): Result[EffectLockfile, BootstrapError] = {
    val path = Bootstrap.getEffectLockFile(projectPath)
    if (!merge) {
      return Ok(EffectLockfile(Map.empty))
    }
    FileOps.exists(path) match {
      case Err(e) => Err(BootstrapError.FileError(s"IO error: ${e.getMessage}"))
      case Ok(false) => Ok(EffectLockfile(Map.empty))
      case Ok(true) => EffectLockfileParser.parse(path).mapErr(BootstrapError.EffectLockParseError.apply)
    }
  }

  // -- Release and Outdated Section --

  /**
    * Package the current project and release it on GitHub.
    */
  def release(flix: Flix)(implicit out: PrintStream): Result[Unit, BootstrapError] = {
    implicit val formatter: Formatter = flix.getFormatter

    // Ensure that we have a manifest
    val manifest = optManifest match {
      case Some(m) => m
      case None => return Result.Err(BootstrapError.ReleaseError(ReleaseError.MissingManifest))
    }

    // Check if `github` option is present
    val githubRepo = manifest.repository match {
      case Some(r) => r
      case None => return Result.Err(BootstrapError.ReleaseError(ReleaseError.MissingRepository))
    }

    // Check if `--github-token` option is present
    val token = flix.options.githubToken match {
      case Some(k) => k
      case None => return Result.Err(BootstrapError.ReleaseError(ReleaseError.MissingToken))
    }

    if (!flix.options.assumeYes) {
      // Ask for confirmation
      out.print(s"Release ${formatter.blue(s"github:$githubRepo")} ${formatter.yellow(s"v${manifest.version}")}? [y/N]: ")
      val response = readLine()
      response.toLowerCase match {
        case "y" => // Continue
        case "yes" => // Continue
        case _ => return Result.Err(BootstrapError.ReleaseError(ReleaseError.Cancelled))
      }
    }

    // Build artifacts
    out.println("Building project...")
    buildPkg(flix) match {
      case Ok(_) => // Continue
      case Err(e) => return Result.Err(e)
    }

    // Publish to GitHub
    out.println("Publishing a new release...")
    val artifacts = List(Bootstrap.getPkgFile(projectPath), Bootstrap.getManifestFile(projectPath))
    val publishResult = GitHub.publishRelease(githubRepo, manifest.version, artifacts, token)
    publishResult match {
      case Ok(()) => // Continue
      case Err(e) => return Result.Err(BootstrapError.ReleaseError(e))
    }

    out.println(formatter.green(
      s"""
         |Successfully released v${manifest.version}
         |${formatter.underline(s"https://github.com/${githubRepo.owner}/${githubRepo.repo}/releases/tag/v${manifest.version}")}
         |""".stripMargin
    ))

    Result.Ok(())
  }

  /**
    * Show dependencies which have newer versions available.
    *
    * A dependency is compared by the version it is built at, which can be greater than the
    * version the project declares, since a declaration is only the least version the project can
    * be built with.
    *
    * A dependency that is built at its newest release has no newer version to move to, but it is
    * listed all the same when the project declares a version below the one it is built at. The
    * version it is built at is one the project can declare instead, and [[upgrade]] declares it.
    *
    * @return `true` if any dependency is listed, `false` if everything is up to date.
    */
  def outdated(flix: Flix)(implicit out: PrintStream): Result[Boolean, BootstrapError] = {
    implicit val formatter: Formatter = flix.getFormatter

    val flixDeps = optManifest.map(FlixPackageManager.findFlixDependencies).getOrElse(Nil)

    val rows = flixDeps.flatMap { dep =>
      // A dependency that has not been resolved is built at no version, and is compared by the
      // version that is declared.
      val built = builtVersions.getOrElse(dep.id, dep.version)
      val updates = FlixPackageManager.findAvailableUpdates(dep.id, built, flix.options.githubToken) match {
        case Ok(u) => u
        case Err(e) => return Result.Err(BootstrapError.FlixPackageError(e))
      }

      // A dependency is listed when there is a newer version to move to, and when the version it
      // is declared at is below the version it is built at, which is one it can declare instead.
      if (updates.isEmpty && built == dep.version)
        None
      else
        Some(List(
          s"${dep.id.owner}/${dep.id.name}",
          dep.version.toString,
          built.toString,
          updates.major.map(v => v.toString).getOrElse(""),
          updates.minor.map(v => v.toString).getOrElse(""),
          updates.patch.map(v => v.toString).getOrElse(""),
        ))
    }

    if (rows.isEmpty) {
      out.println(formatter.green(
        """
          |All dependencies are up to date
          |""".stripMargin
      ))
      Result.Ok(false)
    } else {
      out.println("")
      out.println(formatter.table(
        List("package", "declared", "built", "major", "minor", "patch"),
        List(formatter.blue, formatter.cyan, formatter.cyan, formatter.yellow, formatter.yellow, formatter.yellow),
        rows
      ))
      out.println("")
      Result.Ok(true)
    }
  }
}
