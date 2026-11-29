/*
 * Copyright 2026 Alexander Sommer, Samuel Skovbakke
 *
 * Use of this source code is governed by the Apache 2.0 license
 * that can be found in the LICENSE.md file.
 */
package ca.uwaterloo.flix.language.ast.shared

import ca.uwaterloo.flix.language.ast.Symbol

sealed trait EffSymOrRigidVar {
  def name: String
}

object EffSymOrRigidVar {

  case class Eff(symbol: Symbol.EffSym) extends EffSymOrRigidVar {
    def name: String = symbol.name
  }

  /** A heap effect of a region, e.g. `Read[r]`. */
  case class HeapEff(symbol: Symbol.EffSym, region: String) extends EffSymOrRigidVar {
    def name: String = s"${symbol.name}[$region]"
  }

  case class RigidVar(symbol: Symbol.KindedTypeVarSym) extends EffSymOrRigidVar {
    def name: String = symbol.text match {
      case VarText.Absent => "???"
      case VarText.SourceText(s) => s
    }
  }
}
