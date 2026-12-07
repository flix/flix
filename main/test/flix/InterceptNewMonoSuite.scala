package flix

import ca.uwaterloo.flix.util.{FlixSuite, Options}

/**
  * Runs the tests of `intercept` with the second monomorphizer (`--Xnewmono`), which lowers it on its own.
  */
class InterceptNewMonoSuite extends FlixSuite(incremental = false) {
  implicit val options: Options = Options.TestWithLibAll.copy(xnewmono = true)

  mkTest("main/test/flix/Test.Exp.Intercept.flix", prelude = Some("main/test/flix/Prelude.flix"))

}
