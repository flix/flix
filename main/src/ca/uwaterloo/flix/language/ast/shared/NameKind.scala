/*
 * Copyright 2027 Magnus Madsen
 *
 * Use of this source code is governed by the Apache 2.0 license
 * that can be found in the LICENSE.md file.
 */
package ca.uwaterloo.flix.language.ast.shared

/**
  * A common super-type for what a name is: an ordinary name, the wildcard, or a wildcard with a label.
  */
sealed trait NameKind

object NameKind {

  /**
    * An ordinary name, e.g. `x` or `Foo`.
    */
  case object Ordinary extends NameKind

  /**
    * The wildcard `_`.
    */
  case object Wild extends NameKind

  /**
    * A wildcard with a label, e.g. `_x`.
    *
    * @param label the name without its underscore, e.g. `x` for `_x`.
    */
  case class LabelledWild(label: String) extends NameKind

  /**
    * Returns the kind of the given `name`.
    *
    * This is the place that reads the underscore of a name. A phase should match on the result,
    * and not look at the character itself.
    */
  def of(name: String): NameKind = {
    if (name == "_") {
      Wild
    } else if (name.startsWith("_")) {
      LabelledWild(name.substring(1))
    } else {
      Ordinary
    }
  }

}
