package ca.uwaterloo.flix.language.ast

import ca.uwaterloo.flix.language.ast.shared.NameKind
import org.scalatest.funsuite.AnyFunSuite

class TestNameKind extends AnyFunSuite {

  test("Ordinary.01") {
    assertResult(NameKind.Ordinary)(NameKind.of("x"))
  }

  test("Ordinary.02") {
    assertResult(NameKind.Ordinary)(NameKind.of("Foo"))
  }

  test("Ordinary.03") {
    // An underscore inside a name is part of an ordinary name.
    assertResult(NameKind.Ordinary)(NameKind.of("foo_bar"))
  }

  test("Wild.01") {
    assertResult(NameKind.Wild)(NameKind.of("_"))
  }

  test("LabelledWild.01") {
    assertResult(NameKind.LabelledWild("x"))(NameKind.of("_x"))
  }

  test("LabelledWild.02") {
    assertResult(NameKind.LabelledWild("Foo"))(NameKind.of("_Foo"))
  }

}
