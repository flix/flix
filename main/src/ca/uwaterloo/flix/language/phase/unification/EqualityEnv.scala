/*
 * Copyright 2025 Matthew Lutze
 *
 * Use of this source code is governed by the Apache 2.0 license
 * that can be found in the LICENSE.md file.
 */
package ca.uwaterloo.flix.language.phase.unification

import ca.uwaterloo.flix.language.ast.shared.AssocTypeDef
import ca.uwaterloo.flix.language.ast.{Symbol, Type, TypeHead}

/**
  * Maintains information about associated type definitions.
  */
object EqualityEnv {
  val empty: EqualityEnv = EqualityEnv(Map.empty)
}

case class EqualityEnv(private val m: Map[(Symbol.AssocTypeSym, TypeHead), AssocTypeDef]) {

  /**
    * Returns the value of the associated type, if it is defined.
    */
  def getAssocDef(sym: Symbol.AssocTypeSym, tpe: Type): Option[AssocTypeDef] = {
    for {
      head <- TypeHead.fromType(tpe)
      assoc <- m.get((sym, head))
    } yield assoc
  }

  /**
    * Returns the environment where `f` is applied to the value of every associated type definition.
    */
  def mapDefs(f: Type => Type): EqualityEnv = EqualityEnv(m.map {
    case (key, AssocTypeDef(tparams, arg, ret)) => key -> AssocTypeDef(tparams, arg, f(ret))
  })

  /**
    * Adds the given associate type to the environment.
    */
  def addAssocTypeDef(sym: Symbol.AssocTypeSym, arg: Type, ret: Type): EqualityEnv = {
    TypeHead.fromType(arg) match {
      // Resiliency: Ignore this instance if it's not well-formed
      case None => this

      case Some(head) =>
        // tparams are Nil because we are adding instances directly, but not schemas of instances
        val tparams = Nil
        val defn = AssocTypeDef(tparams, arg, ret)

        EqualityEnv(m + ((sym, head) -> defn))
    }
  }
}
