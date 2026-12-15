/*
 * Copyright 2021 Jonathan Lindegaard Starup
 *
 * Use of this source code is governed by the Apache 2.0 license
 * that can be found in the LICENSE.md file.
 */

package ca.uwaterloo.flix.language.phase.jvm.classes

import ca.uwaterloo.flix.api.Flix
import ca.uwaterloo.flix.language.ast.SourceLocation
import ca.uwaterloo.flix.language.phase.jvm.ClassMaker.mkInterface
import ca.uwaterloo.flix.language.phase.jvm.Instructions.*
import ca.uwaterloo.flix.language.phase.jvm.Mangle.{DevFlixRuntime, mkDesc}
import ca.uwaterloo.flix.language.phase.jvm.{JvmClass, Mangle}
import org.objectweb.asm.MethodVisitor

import java.lang.constant.ClassDesc

/**
  * The `Result` interface, the return type of every compiled Flix function.
  *
  * A `Result` is one of [[GenValue]] (a finished computation), [[GenThunk]] (a computation
  * still to run), or [[GenSuspension]] (a computation stopped by an effect operation).
  */
object GenResult {

  /** The JVM class descriptor for the generated `Result` class. */
  val Desc: ClassDesc = mkDesc(DevFlixRuntime, Mangle.mkClassName("Result"))

  def gen()(implicit flix: Flix): JvmClass = {
    val cm = mkInterface(this.Desc)
    cm.closeClassMaker()
  }

  /**
    * Expects a Result on the stack and leaves a non-Thunk Result.
    * [..., Result] --> [..., Suspension|Value]
    */
  def unwindThunk()(implicit mv: MethodVisitor): Unit = {
    whileLoop(Condition.NE) {
      DUP()
      INSTANCEOF(GenThunk.Desc)
    } {
      CHECKCAST(GenThunk.Desc)
      INVOKEINTERFACE(GenThunk.InvokeMethod)
    }
  }

  /**
    * Expects a Result on the stack.
    * If the result is a Suspension, this will return a modified Suspension.
    * If the result in NOT a Suspension, this will leave it on the stack.
    * [..., Result] --> [..., Thunk|Value]
    * side effect: Will return a modified suspension if a suspension occurs
    */
  private def handleSuspension(pc: Int, newFrame: MethodVisitor => Unit, setPc: MethodVisitor => Unit)(implicit mv: MethodVisitor): Unit = {
    DUP()
    INSTANCEOF(GenSuspension.Desc)
    ifCondition(Condition.NE) {
      DUP()
      CHECKCAST(GenSuspension.Desc) // [..., s]
      // Add our new frame
      NEW(GenSuspension.Desc)
      DUP()
      INVOKESPECIAL(GenSuspension.Constructor) // [..., s, s']
      SWAP() // [..., s', s]
      DUP2() // [..., s', s, s', s]
      GETFIELD(GenSuspension.EffSymField)
      PUTFIELD(GenSuspension.EffSymField) // [..., s', s]
      DUP2()
      GETFIELD(GenSuspension.EffOpField)
      PUTFIELD(GenSuspension.EffOpField) // [..., s', s]
      DUP2()
      GETFIELD(GenSuspension.ResumptionField)
      PUTFIELD(GenSuspension.ResumptionField) // [..., s', s]
      DUP2()
      GETFIELD(GenSuspension.PrefixField) // [..., s', s, s', s.prefix]
      // Make the new frame and push it
      newFrame(mv)
      DUP()
      pushInt(pc)
      setPc(mv)
      INVOKEINTERFACE(GenFrames.PushMethod) // [..., s', s, s', prefix']
      PUTFIELD(GenSuspension.PrefixField) // [..., s', s]
      POP() // [..., s']
      // Return the suspension up the stack
      xReturn(GenSuspension.Desc)
    }
  }

  /**
    * Expects a Result on the stack and leaves a Value.
    * This might return if a Suspension is encountered.
    * [..., Result] --> [..., Value.value: tpe]
    * side effect: Will return any Suspension found
    */
  def unwindThunkToValue(pc: Int, newFrame: MethodVisitor => Unit, setPc: MethodVisitor => Unit)(implicit mv: MethodVisitor): Unit = {
    unwindThunk()
    handleSuspension(pc, newFrame, setPc)
    CHECKCAST(GenValue.Desc) // Cannot fail
  }

  /**
    * Expects a Result on the stack and leaves something of the given tpe but erased.
    * Assumes that the result is control-pure, i.e. it is not a suspension and will never return a suspension through a thunk.
    * [..., Result] --> [..., Value.value: tpe]
    * side effect: crashes on suspensions
    */
  def unwindSuspensionFreeThunkToType(tpe: ClassDesc, errorHint: String, loc: SourceLocation)(implicit mv: MethodVisitor): Unit = {
    unwindThunk()
    crashIfSuspension(errorHint, loc)
    CHECKCAST(GenValue.Desc) // Cannot fail
    GETFIELD(GenValue.fieldFromType(tpe))
    castIfNotPrim(tpe)
  }

  /**
    * Expects a Result on the stack and leaves a Value.
    * Assumes that the result is control-pure, i.e. it is not a suspension and will never return a suspension through a thunk.
    * [..., Result] --> [..., Value]
    * side effect: crashes on suspensions
    */
  def unwindSuspensionFreeThunk(errorHint: String, loc: SourceLocation)(implicit mv: MethodVisitor): Unit = {
    unwindThunk()
    crashIfSuspension(errorHint, loc)
    CHECKCAST(GenValue.Desc)
  }

  /**
    * [..., Result] -> [..., Value|Thunk]
    * side effect: if the result is a suspension, a [[GenUnhandledEffectError]] is thrown.
    */
  def crashIfSuspension(errorHint: String, loc: SourceLocation)(implicit mv: MethodVisitor): Unit = {
    DUP()
    INSTANCEOF(GenSuspension.Desc)
    ifCondition(Condition.NE) {
      CHECKCAST(GenSuspension.Desc)
      NEW(GenUnhandledEffectError.Desc)
      // [.., suspension, UEE] -> [.., suspension, UEE, UEE, suspension]
      DUP2()
      SWAP()
      pushString(errorHint)
      pushLoc(loc)
      // [.., suspension, UEE, UEE, suspension, info, rsl] -> [.., suspension, UEE]
      INVOKESPECIAL(GenUnhandledEffectError.Constructor)
      ATHROW()
    }
  }

}
