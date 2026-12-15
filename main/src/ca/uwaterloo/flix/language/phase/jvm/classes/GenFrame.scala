/*
 * Copyright 2021 Jonathan Lindegaard Starup
 *
 * Use of this source code is governed by the Apache 2.0 license
 * that can be found in the LICENSE.md file.
 */

package ca.uwaterloo.flix.language.phase.jvm.classes

import ca.uwaterloo.flix.api.Flix
import ca.uwaterloo.flix.language.phase.jvm.ClassMaker.Final.NotFinal
import ca.uwaterloo.flix.language.phase.jvm.ClassMaker.Visibility.IsPublic
import ca.uwaterloo.flix.language.phase.jvm.ClassMaker.{InterfaceMethod, StaticInterfaceMethod, mkInterface}
import ca.uwaterloo.flix.language.phase.jvm.Instructions.*
import ca.uwaterloo.flix.language.phase.jvm.Mangle.{DevFlixRuntime, mkDesc}
import ca.uwaterloo.flix.language.phase.jvm.MethodTypeDescs.mkDescriptor
import ca.uwaterloo.flix.language.phase.jvm.{JvmClass, Mangle}
import org.objectweb.asm.MethodVisitor

import java.lang.constant.ClassDesc

/** Frame is really just java.util.Function<Value, Result> * */
object GenFrame {

  /** The JVM class descriptor for the generated `Frame` class. */
  val Desc: ClassDesc = mkDesc(DevFlixRuntime, Mangle.mkClassName("Frame"))

  def gen()(implicit flix: Flix): JvmClass = {
    val cm = mkInterface(this.Desc)

    cm.mkInterfaceMethod(ApplyMethod)
    cm.mkStaticInterfaceMethod(StaticApplyMethod, IsPublic, NotFinal, staticApplyIns(_))

    cm.closeClassMaker()
  }

  def ApplyMethod: InterfaceMethod = InterfaceMethod(this.Desc, "applyFrame", mkDescriptor(GenValue.Desc)(GenResult.Desc))

  def StaticApplyMethod: StaticInterfaceMethod = StaticInterfaceMethod(
    this.Desc,
    "applyFrameStatic",
    mkDescriptor(GenFrame.Desc, GenValue.Desc)(GenResult.Desc)
  )

  private def staticApplyIns(implicit mv: MethodVisitor): Unit = {
    withName(0, GenFrame.Desc) { fun =>
      withName(1, GenValue.Desc) { resumeArg =>
        fun.load()
        resumeArg.load()
        INVOKEINTERFACE(GenFrame.ApplyMethod)
        ARETURN()
      }
    }
  }

}
