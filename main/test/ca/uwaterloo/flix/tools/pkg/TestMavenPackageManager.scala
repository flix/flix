package ca.uwaterloo.flix.tools.pkg

import ca.uwaterloo.flix.api.Bootstrap
import ca.uwaterloo.flix.tools.pkg.PkgTestUtils.ManifestPath
import ca.uwaterloo.flix.util.Formatter
import ca.uwaterloo.flix.util.Result.{Err, Ok}
import org.scalatest.DoNotDiscover
import org.scalatest.funsuite.AnyFunSuite

import java.nio.file.Files

@DoNotDiscover
class TestMavenPackageManager extends AnyFunSuite {
  val f: Formatter = Formatter.NoFormatter

  test("Do not run coursier without Maven dependencies") {
    val toml = {
      """
        |[package]
        |version = "0.0.0"
        |flix = "0.0.0"
        |
        |""".stripMargin
    }

    val manifest = ManifestParser.parse(toml, ManifestPath) match {
      case Ok(m) => m
      case Err(e) => fail(e.message(f))
    }

    val path = Files.createTempDirectory("")
    MavenPackageManager.installAll(List(manifest), path)(f, System.out) match {
      case Ok(l) => assertResult(Nil)(l)
      case Err(e) => fail(e.message(f))
    }

    // The cache directory is only created when coursier runs.
    assert(!Files.exists(Bootstrap.getLibraryDirectory(path).resolve(MavenPackageManager.DirName)))
  }

}
