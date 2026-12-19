/*
 * Copyright 2021 Jonathan Lindegaard Starup
 *
 * Use of this source code is governed by the Apache 2.0 license
 * that can be found in the LICENSE.md file.
 */

package ca.uwaterloo.flix.language.phase.jvm

import ca.uwaterloo.flix.api.{CompilerConstants, Flix, FlixEvent}
import ca.uwaterloo.flix.language.ast.JvmAst.{Clo, Def, Expr, LocalParam, OffsetFormalParam, Root}
import ca.uwaterloo.flix.language.ast.{Purity, SimpleType, SourceLocation, Symbol}
import ca.uwaterloo.flix.language.jvm.ClassDescs
import ca.uwaterloo.flix.language.phase.jvm.ClassMaker.{ConstructorMethod, InstanceField, StaticMethod}
import ca.uwaterloo.flix.language.phase.jvm.Instructions.*
import ca.uwaterloo.flix.language.phase.jvm.classes.{GenAbstractArrow, GenArrow, GenFrame, GenResult, GenThunk, GenUnit, GenValue}
import ca.uwaterloo.flix.util.ParOps
import org.objectweb.asm.{ClassWriter, Label, MethodVisitor, Opcodes}

import java.lang.constant.{ClassDesc, MethodTypeDesc}
import java.lang.constant.ConstantDescs.{CD_Object, CD_int}

/**
  * Generates byte code for the function and closure classes.
  */
object GenFunAndClosureClasses {

  /**
    * Returns the descriptor of the function class `Def$Name` of `sym`.
    *
    * String.charAt     =>    String/Def$charAt
    * List.length       =>    List/Def$length
    */
  def defnDesc(sym: Symbol.DefnSym): ClassDesc =
    Mangle.mkDesc(sym.namespace, Mangle.mkClassName("Def", sym.name))

  /**
    * Returns the descriptor of the closure class `Clo$Name` of `sym`.
    *
    * String.charAt     =>    String/Clo$charAt
    * List.map          =>    List/Clo$map
    */
  def closureDesc(sym: Symbol.DefnSym): ClassDesc =
    Mangle.mkDesc(sym.namespace, Mangle.mkClassName("Clo", sym.name))

  /**
    * Emits instructions that run the def `sym`, of type `Unit -> t`, to completion and discard
    * its result.
    *
    * The def's function class is instantiated, the `Unit` singleton is stored in its `arg0`
    * field, and the resulting thunk is unwound. If the def suspends, an unhandled effect error
    * is thrown, using `errorHint` in its message.
    *
    * [...] -> [...]
    */
  def runUnitDef(sym: Symbol.DefnSym, errorHint: String)(implicit mv: MethodVisitor): Unit = {
    val desc = defnDesc(sym)
    NEW(desc)
    DUP()
    INVOKESPECIAL(ConstructorMethod(desc, Nil))
    DUP()
    GETSTATIC(GenUnit.SingletonField)
    PUTFIELD(InstanceField(desc, "arg0", CD_Object))
    GenResult.unwindSuspensionFreeThunk(errorHint, sym.loc)
    POP()
  }

  /**
    * Returns the `static void runTest()` method on the function class of the test `sym`.
    *
    * The method runs the test (see [[runUnitDef]]). Only the function class of a test has it.
    */
  def testShimMethod(sym: Symbol.DefnSym): StaticMethod =
    StaticMethod(defnDesc(sym), "runTest", MethodTypeDescs.NothingToVoid)

  /**
    * Returns the function- and closure-classes for the given `defs` and `clos`.
    */
  def gen(defs: Map[Symbol.DefnSym, Def], clos: Map[Symbol.DefnSym, Clo])(implicit root: Root, flix: Flix): List[JvmClass] = {
    val functionClasses = ParOps.parMap(defs.values)(genFunctionClass)
    val closureClasses = ParOps.parMap(clos.values)(genClosureClass)
    (functionClasses ++ closureClasses).toList
  }

  /**
    * Returns the function class of `defn`.
    */
  private def genFunctionClass(defn: Def)(implicit root: Root, flix: Flix): JvmClass =
    flix.profile(defn.sym, defn.loc) {
      val functionName = defnDesc(defn.sym)
      val code = if (isControlPure(defn))
        genControlPureFunction(functionName, defn)
      else
        genControlImpureFunction(functionName, defn)
      flix.emitEvent(FlixEvent.EmittedClass(defn.sym, code.length))
      JvmClass(functionName, code)
    }

  /**
    * Returns the closure class of `clo`.
    */
  private def genClosureClass(clo: Clo)(implicit root: Root, flix: Flix): JvmClass =
    flix.profile(clo.sym, clo.loc) {
      val closureName = closureDesc(clo.sym)
      val code = genClosure(closureName, clo)
      flix.emitEvent(FlixEvent.EmittedClass(clo.sym, code.length))
      JvmClass(closureName, code)
    }

  private def isControlPure(defn: Def): Boolean = Purity.isControlPure(defn.expr.purity)

  /**
    * Generates the following code for control-pure functions.
    *
    * {{{
    * public final class Def$example extends Fn2$Obj$Int$Obj implements Frame {
    *   // function arguments
    *   public Object arg0;
    *   public int arg1
    *
    *   public final Result invoke() { return this.staticApply((Tagged$) this.arg0, this.arg1); }
    *
    *   // Assuming the concrete type of Obj is `Tagged$`
    *   public final Result staticApply(Tagged$ var0, int var1) {
    *     EnterLabel:
    *     // body code ...
    *   }
    *
    *   // only if the function is a test
    *   public static final void runTest() { ... }
    * }
    * }}}
    */
  private def genControlPureFunction(className: ClassDesc, defn: Def)(implicit root: Root, flix: Flix): Array[Byte] = {
    val visitor = ClassMaker.mkClassWriter()

    // Header
    val functionInterface = GenArrow.descOfArrowType(defn.arrowType)
    visitor.visit(CompilerConstants.JvmTargetVersion, Opcodes.ACC_PUBLIC + Opcodes.ACC_FINAL, ClassDescs.internalNameOf(className), null,
      ClassDescs.internalNameOf(functionInterface), null)
    visitor.visitSource(defn.loc.source.name, null)

    compileConstructor(functionInterface, visitor)

    // Methods
    compileStaticInvokeMethod(visitor, className, defn)
    compileStaticApplyMethod(visitor, className, defn)
    if (defn.ann.isTest) compileTestShimMethod(visitor, defn)

    visitor.visitEnd()
    visitor.toByteArray
  }

  /**
    * Generates the following code for control-impure functions.
    *
    * {{{
    * public final class Def$example extends Fn2$Obj$Int$Obj implements Frame {
    *   // locals variables
    *   public int l0;
    *   public char l1;
    *   public String l2;
    *   // function arguments
    *   public Object arg0;
    *   public int arg1
    *
    *   public final Result invoke() { return this.applyFrame(null); }
    *
    *   public final Result applyFrame(Value resumptionArg) {
    *     // fields are put into the local frame according to symbol data
    *     int ? = this.l0;
    *     char ? = this.l1;
    *     String ? = this.l2;
    *
    *     EnterLabel:
    *
    *     Object ? = this.arg0;
    *     int ? = this.arg1;
    *
    *     // body code ...
    *   }
    *
    *   public final Def$example copy {
    *     Def$example x = new Def$example();
    *     x.arg0 = this.arg0;
    *     x.arg1 = this.arg1
    *     x.l0 = this.l0;
    *     x.l1 = this.l1;
    *     x.l2 = this.l2;
    *     return x;
    *   }
    *
    *   // only if the function is a test
    *   public static final void runTest() { ... }
    * }
    * }}}
    */
  private def genControlImpureFunction(className: ClassDesc, defn: Def)(implicit root: Root, flix: Flix): Array[Byte] = {
    val visitor = ClassMaker.mkClassWriter()

    // Header
    val functionInterface = GenArrow.descOfArrowType(defn.arrowType)
    val frameInterface = GenFrame
    visitor.visit(CompilerConstants.JvmTargetVersion, Opcodes.ACC_PUBLIC + Opcodes.ACC_FINAL, ClassDescs.internalNameOf(className), null,
      ClassDescs.internalNameOf(functionInterface), Array(ClassDescs.internalNameOf(frameInterface.Desc)))
    visitor.visitSource(defn.loc.source.name, null)

    // Fields — lparams use erased types (like fparams) so setPc can store without casting
    for ((x, i) <- defn.lparams.zipWithIndex) {
      visitor.visitField(Opcodes.ACC_PUBLIC, s"l$i", TypeDescs.toErasedClassDesc(x.tpe).descriptorString(), null, null)
    }
    visitor.visitField(Opcodes.ACC_PUBLIC, "pc", CD_int.descriptorString(), null, null)

    compileConstructor(functionInterface, visitor)

    // Methods
    compileInvokeMethod(visitor, className)
    compileFrameMethod(visitor, className, Nil, defn.fparams, defn.lparams, defn.pcPoints, defn.expr, defn.loc)
    compileCopyMethod(visitor, className, Nil, defn.fparams, defn.lparams)
    if (defn.ann.isTest) compileTestShimMethod(visitor, defn)

    visitor.visitEnd()
    visitor.toByteArray
  }

  /**
    * Generates the following code for closures.
    *
    * {{{
    * public final class Clo$example$152 extends Clo2$Obj$Int$Obj implements Frame {
    *   // locals variables
    *   public int l0;
    *   public char l1;
    *   public String l2;
    *   // closure params
    *   public int clo0;
    *   public byte clo1;
    *   // function arguments
    *   public Object arg0;
    *   public int arg1
    *
    *   public final Result invoke() { return this.applyFrame(null); }
    *
    *   public final Result applyFrame(Value resumptionArg) {
    *     // fields are put into the local frame according to symbol data
    *     int ? = this.l0;
    *     char ? = this.l1;
    *     String ? = this.l2;
    *
    *     EnterLabel:
    *
    *     int ? = this.clo0;
    *     byte ? = this.clo1;
    *     Object ? = this.arg0;
    *     int ? = this.arg1;
    *
    *     // body code ...
    *   }
    *
    *   public final Clo$example$152 copy {
    *     Clo$example$152 x = new Clo$example$152();
    *     x.arg0 = this.arg0;
    *     x.arg1 = this.arg1
    *     x.clo0 = this.clo0;
    *     x.clo1 = this.clo1;
    *     x.l0 = this.l0;
    *     x.l1 = this.l1;
    *     x.l2 = this.l2;
    *     return x;
    *   }
    *
    *   public Clo2$Obj$Int$Obj getUniqueThreadClosure() {
    *     Clo$example$152 x = new Clo$example$152();
    *     x.clo0 = this.clo0;
    *     x.clo1 = this.clo1;
    *     return x;
    *   }
    * }
    * }}}
    */
  private def genClosure(className: ClassDesc, clo: Clo)(implicit root: Root, flix: Flix): Array[Byte] = {
    val visitor = ClassMaker.mkClassWriter()

    // Header
    val functionInterface = GenAbstractArrow.descOfArrowType(clo.arrowType)
    val frameInterface = GenFrame
    visitor.visit(CompilerConstants.JvmTargetVersion, Opcodes.ACC_PUBLIC + Opcodes.ACC_FINAL, ClassDescs.internalNameOf(className), null,
      ClassDescs.internalNameOf(functionInterface), Array(ClassDescs.internalNameOf(frameInterface.Desc)))
    visitor.visitSource(clo.loc.source.name, null)

    // Fields
    val closureArgTypes = clo.cparams.map(_.tpe)
    for ((argType, index) <- closureArgTypes.zipWithIndex) {
      val field = visitor.visitField(Opcodes.ACC_PUBLIC, s"clo$index", TypeDescs.toClassDesc(argType).descriptorString(), null, null)
      field.visitEnd()
    }
    // lparams use erased types (like fparams) so setPc can store without casting
    for ((x, i) <- clo.lparams.zipWithIndex) {
      visitor.visitField(Opcodes.ACC_PUBLIC, s"l$i", TypeDescs.toErasedClassDesc(x.tpe).descriptorString(), null, null)
    }
    visitor.visitField(Opcodes.ACC_PUBLIC, "pc", CD_int.descriptorString(), null, null)

    compileConstructor(functionInterface, visitor)

    // Methods
    compileInvokeMethod(visitor, className)
    compileFrameMethod(visitor, className, clo.cparams, clo.fparams, clo.lparams, clo.pcPoints, clo.expr, clo.loc)
    compileCopyMethod(visitor, className, clo.cparams, clo.fparams, clo.lparams)
    compileGetUniqueThreadClosureMethod(visitor, className, clo)

    visitor.visitEnd()
    visitor.toByteArray
  }

  /**
    * Compiles the method that runs the test `defn` (see [[testShimMethod]]).
    */
  private def compileTestShimMethod(visitor: ClassWriter, defn: Def): Unit = {
    val method = testShimMethod(defn.sym)
    implicit val m: MethodVisitor = visitor.visitMethod(Opcodes.ACC_PUBLIC + Opcodes.ACC_FINAL + Opcodes.ACC_STATIC, method.name, method.d.descriptorString(), null, null)
    m.visitCode()

    runUnitDef(defn.sym, s"in shim method of ${defn.sym}")
    RETURN()

    m.visitMaxs(999, 999)
    m.visitEnd()
  }

  private def compileConstructor(superClass: ClassDesc, visitor: ClassWriter): Unit = {
    val constructor = visitor.visitMethod(Opcodes.ACC_PUBLIC, ClassMaker.ConstructorMethodName, MethodTypeDescs.NothingToVoid.descriptorString(), null, null)

    constructor.visitVarInsn(Opcodes.ALOAD, 0)
    constructor.visitMethodInsn(Opcodes.INVOKESPECIAL, ClassDescs.internalNameOf(superClass), ClassMaker.ConstructorMethodName,
      MethodTypeDescs.NothingToVoid.descriptorString(), false)
    constructor.visitInsn(Opcodes.RETURN)

    constructor.visitMaxs(999, 999)
    constructor.visitEnd()
  }

  private def staticApplyMethod(className: ClassDesc, defn: Def)(implicit root: Root): StaticMethod =
    StaticMethod(className, ClassMaker.StaticApplyMethodName, MethodTypeDescs.mkDescriptor(defn.fparams.map(fp => TypeDescs.toClassDesc(fp.tpe)) *)(GenResult.Desc))

  private def compileStaticApplyMethod(visitor: ClassWriter, className: ClassDesc, defn: Def)(implicit root: Root, flix: Flix): Unit = {
    // Method header
    val method = staticApplyMethod(className, defn)
    val modifiers = Opcodes.ACC_PUBLIC + Opcodes.ACC_FINAL + Opcodes.ACC_STATIC
    implicit val m: MethodVisitor = visitor.visitMethod(modifiers, method.name, method.d.descriptorString(), null, null)
    m.visitCode()
    addLoc(defn.loc)

    // used for self-recursive tail calls
    val enterLabel = new Label()
    m.visitLabel(enterLabel)

    // Generate the expression
    val localOffset = 0
    val labelEnv = Map.empty[Symbol.LabelSym, Label]
    val ctx = GenExpression.DirectStaticContext(enterLabel, labelEnv, localOffset)
    GenExpression.compileExpr(defn.expr)(m, ctx, root, flix)

    xReturn(GenResult.Desc)


    m.visitMaxs(999, 999)
    m.visitEnd()
  }

  private def compileStaticInvokeMethod(visitor: ClassWriter, className: ClassDesc, defn: Def)(implicit root: Root): Unit = {
    implicit val m: MethodVisitor = visitor.visitMethod(Opcodes.ACC_PUBLIC + Opcodes.ACC_FINAL, GenThunk.InvokeMethod.name,
      MethodTypeDescs.mkDescriptor()(GenResult.Desc).descriptorString(), null, null)
    m.visitCode()

    val functionInterface = GenArrow.descOfArrowType(defn.arrowType)
    // Putting args on the Fn class
    for ((fp, i) <- defn.fparams.zipWithIndex) {
      // Load the `this` pointer
      m.visitVarInsn(Opcodes.ALOAD, 0)
      // Load arg i
      m.visitFieldInsn(Opcodes.GETFIELD, ClassDescs.internalNameOf(functionInterface),
        s"arg$i", TypeDescs.toErasedClassDesc(fp.tpe).descriptorString())
      // Insert cast to concrete type
      castIfNotPrim(TypeDescs.toClassDesc(fp.tpe))
    }

    val method = staticApplyMethod(className, defn)
    m.visitMethodInsn(Opcodes.INVOKESTATIC, ClassDescs.internalNameOf(className), method.name, method.d.descriptorString(), false)

    xReturn(GenResult.Desc)

    m.visitMaxs(999, 999)
    m.visitEnd()
  }

  private def compileInvokeMethod(visitor: ClassWriter, className: ClassDesc): Unit = {
    implicit val m: MethodVisitor = visitor.visitMethod(Opcodes.ACC_PUBLIC + Opcodes.ACC_FINAL, GenThunk.InvokeMethod.name,
      MethodTypeDescs.mkDescriptor()(GenResult.Desc).descriptorString(), null, null)
    m.visitCode()

    val applyMethod = GenFrame.ApplyMethod
    m.visitVarInsn(Opcodes.ALOAD, 0)
    m.visitInsn(Opcodes.ACONST_NULL)
    m.visitMethodInsn(Opcodes.INVOKEVIRTUAL, ClassDescs.internalNameOf(className), applyMethod.name, applyMethod.d.descriptorString(), false)

    xReturn(GenResult.Desc)

    m.visitMaxs(999, 999)
    m.visitEnd()
  }

  /**
    * Compiles the frame method of a function or closure with the closure parameters `cparams0`
    * (empty for a function), formal parameters `fparams0`, local parameters `lparams0`, and
    * body `expr`.
    */
  private def compileFrameMethod(visitor: ClassWriter,
                                 className: ClassDesc,
                                 cparams0: List[OffsetFormalParam],
                                 fparams0: List[OffsetFormalParam],
                                 lparams0: List[LocalParam],
                                 pcPoints: Int,
                                 expr: Expr,
                                 loc: SourceLocation)(implicit root: Root, flix: Flix): Unit = {
    // Method header
    val classInternalName = ClassDescs.internalNameOf(className)
    val applyMethod = GenFrame.ApplyMethod
    implicit val m: MethodVisitor = visitor.visitMethod(Opcodes.ACC_PUBLIC + Opcodes.ACC_FINAL, applyMethod.name, applyMethod.d.descriptorString(), null, null)
    val localOffset = 2 // [this: Obj, value: Obj, ...]

    val lparams = lparams0.zipWithIndex.map { case (lp, i) => (s"l$i", lp.offset + localOffset, lp.sym.isWild, TypeDescs.toErasedClassDesc(lp.tpe), Some(TypeDescs.toClassDesc(lp.tpe))) }
    val cparams = cparams0.zipWithIndex.map { case (cp, i) => (s"clo$i", cp.offset + localOffset, false, TypeDescs.toClassDesc(cp.tpe), None) }
    val fparams = fparams0.zipWithIndex.map { case (fp, i) => (s"arg$i", fp.offset + localOffset, false, TypeDescs.toErasedClassDesc(fp.tpe), Some(TypeDescs.toClassDesc(fp.tpe))) }

    def loadParamsOf(params: List[(String, Int, Boolean, ClassDesc, Option[ClassDesc])]): Unit = {
      params.foreach { case (name, offset, _, fieldType, castTo) => loadFromField(m, className, name, offset, fieldType, castTo) }
    }

    m.visitCode()
    addLoc(loc)
    loadParamsOf(lparams)

    // used for self-recursive tail calls
    val enterLabel = new Label()
    m.visitLabel(enterLabel)

    loadParamsOf(cparams)
    loadParamsOf(fparams)

    if (Purity.isControlPure(expr.purity)) {
      val ctx = GenExpression.DirectInstanceContext(enterLabel, Map.empty, localOffset)
      GenExpression.compileExpr(expr)(m, ctx, root, flix)
    } else {
      val pcLabels: Vector[Label] = Vector.range(0, pcPoints).map(_ => new Label())
      if (pcPoints > 0) {
        // the default label is the starting point of the function if pc = 0
        val defaultLabel = new Label()
        m.visitVarInsn(Opcodes.ALOAD, 0)
        m.visitFieldInsn(Opcodes.GETFIELD, classInternalName, "pc", CD_int.descriptorString())
        m.visitTableSwitchInsn(1, pcLabels.length, defaultLabel, pcLabels *)
        m.visitLabel(defaultLabel)
      }

      // Generating the expression
      def newFrame(mv: MethodVisitor): Unit = {
        thisLoad()(mv)
        mv.visitMethodInsn(Opcodes.INVOKEVIRTUAL, classInternalName, copyName, nothingToTDescriptor(className).descriptorString(), false)
      }

      def setPc(mv: MethodVisitor): Unit = {
        SWAP()(mv)
        DUP_X1()(mv)
        SWAP()(mv) // clo, pc ---> clo, clo, pc
        mv.visitFieldInsn(Opcodes.PUTFIELD, classInternalName, "pc", CD_int.descriptorString())
        for ((name, index, isWild, fieldType, _) <- lparams) {
          if (isWild) {
            nop()
          } else {
            DUP()(mv)
            // fieldType is erased (Object for refs), so xLoad always matches the verifier type
            xLoad(fieldType, index)(mv)
            mv.visitFieldInsn(Opcodes.PUTFIELD, classInternalName, name, fieldType.descriptorString())
          }
        }
        POP()(mv)
      }

      // Re-narrow local variable types after resuming at a pcPointLabel.
      // The JVM verifier merges local types at the tableswitch targets; this
      // restores the exact declared types by loading, casting, and re-storing
      // each non-wild, non-primitive local.
      def narrowLocals(mv: MethodVisitor): Unit = {
        for ((_, index, isWild, erasedType, Some(realType)) <- lparams) {
          if (!isWild) {
            if (!realType.isPrimitive) { // primitives don't need narrowing
              xLoad(erasedType, index)(mv)
              castIfNotPrim(realType)(mv)
              xStore(realType, index)(mv)
            }
          }
        }
      }

      val ctx = GenExpression.EffectContext(enterLabel, Map.empty, newFrame, setPc, narrowLocals, localOffset, pcLabels.prepended(null), Array(0))
      GenExpression.compileExpr(expr)(m, ctx, root, flix)
      assert(ctx.pcCounter(0) == pcLabels.size, s"${(className, ctx.pcCounter(0), pcLabels.size)}")
    }

    xReturn(GenResult.Desc)

    m.visitMaxs(999, 999)
    m.visitEnd()
  }

  private def loadFromField(m: MethodVisitor, className: ClassDesc, name: String, localIndex: Int, fieldType: ClassDesc, castTo: Option[ClassDesc]): Unit = {
    implicit val mm: MethodVisitor = m
    // retrieve the erased field
    m.visitVarInsn(Opcodes.ALOAD, 0)
    m.visitFieldInsn(Opcodes.GETFIELD, ClassDescs.internalNameOf(className), name, fieldType.descriptorString())
    // cast the value and store it
    castTo match {
      case Some(targetType) =>
        castIfNotPrim(targetType)
        xStore(targetType, localIndex)
      case None =>
        xStore(fieldType, localIndex)
    }
  }

  /**
    * Make a new `classType` with all the fields set to the same as `this`.
    * A partial copy is without local parameters and without pc
    */
  private def mkCopy(className: ClassDesc, cparams0: List[OffsetFormalParam], fparams0: List[OffsetFormalParam], lparams0: List[LocalParam])(implicit mv: MethodVisitor, root: Root): Unit = {
    val classInternalName = ClassDescs.internalNameOf(className)
    val pc = List(("pc", CD_int))
    val fparams = fparams0.zipWithIndex.map(p => (s"arg${p._2}", TypeDescs.toErasedClassDesc(p._1.tpe)))
    val cparams = cparams0.zipWithIndex.map(p => (s"clo${p._2}", TypeDescs.toClassDesc(p._1.tpe)))
    val lparams = lparams0.zipWithIndex.map(p => (s"l${p._2}", TypeDescs.toErasedClassDesc(p._1.tpe)))
    val params = pc ++ fparams ++ cparams ++ lparams

    NEW(className)
    DUP()
    INVOKESPECIAL(className, ClassMaker.ConstructorMethodName, MethodTypeDescs.NothingToVoid)
    for ((name, fieldType) <- params) {
      DUP()
      thisLoad()
      mv.visitFieldInsn(Opcodes.GETFIELD, classInternalName, name, fieldType.descriptorString())
      mv.visitFieldInsn(Opcodes.PUTFIELD, classInternalName, name, fieldType.descriptorString())
    }
  }

  private val copyName: String = "copy"

  private def nothingToTDescriptor(t: ClassDesc): MethodTypeDesc = {
    MethodTypeDesc.of(t)
  }

  private def compileCopyMethod(visitor: ClassWriter, className: ClassDesc, cparams: List[OffsetFormalParam], fparams: List[OffsetFormalParam], lparams: List[LocalParam])(implicit root: Root): Unit = {
    implicit val m: MethodVisitor = visitor.visitMethod(Opcodes.ACC_PUBLIC + Opcodes.ACC_FINAL, copyName, nothingToTDescriptor(className).descriptorString(), null, null)
    m.visitCode()

    mkCopy(className, cparams, fparams, lparams)
    m.visitInsn(Opcodes.ARETURN)

    m.visitMaxs(999, 999)
    m.visitEnd()
  }

  private def compileGetUniqueThreadClosureMethod(visitor: ClassWriter, className: ClassDesc, clo: Clo)(implicit root: Root): Unit = {
    val (cloArgs, cloResult) = GenArrow.erasedArgsAndResult(clo.arrowType)
    val closureAbstractClass = GenAbstractArrow.desc(cloArgs, cloResult)
    implicit val m: MethodVisitor = visitor.visitMethod(Opcodes.ACC_PUBLIC, GenAbstractArrow.GetUniqueThreadClosureMethod(cloArgs, cloResult).name, MethodTypeDescs.mkDescriptor()(closureAbstractClass).descriptorString(), null, null)
    m.visitCode()

    mkCopy(className, clo.cparams, clo.fparams, clo.lparams)
    m.visitInsn(Opcodes.ARETURN)

    m.visitMaxs(999, 999)
    m.visitEnd()
  }

}
