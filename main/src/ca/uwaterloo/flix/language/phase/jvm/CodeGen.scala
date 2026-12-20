/*
 * Copyright 2017 Magnus Madsen
 * Copyright 2021 Jonathan Lindegaard Starup
 *
 * Use of this source code is governed by the Apache 2.0 license
 * that can be found in the LICENSE.md file.
 */

package ca.uwaterloo.flix.language.phase.jvm

import ca.uwaterloo.flix.api.Flix
import ca.uwaterloo.flix.language.ast.{BytecodeAst, SimpleType, Symbol}
import ca.uwaterloo.flix.language.ast.JvmAst.*
import ca.uwaterloo.flix.language.dbg.AstPrinter.DebugNoOp
import ca.uwaterloo.flix.language.phase.jvm.classes.{GenAbstractArrow, GenArrow, GenCastError, GenEffectCall, GenExtTag, GenExtTagged, GenFlixError, GenFrame, GenFrames, GenFramesCons, GenFramesNil, GenHandler, GenHoleError, GenHost, GenLazy, GenMain, GenMatchError, GenNullaryTag, GenRecord, GenRecordEmpty, GenRecordExtend, GenRegion, GenReifiedSourceLocation, GenResult, GenResumption, GenResumptionCons, GenResumptionNil, GenResumptionWrapper, GenStruct, GenSuspension, GenTag, GenTagged, GenThunk, GenTuple, GenUncaughtExceptionHandler, GenUnhandledEffectError, GenUnit, GenValue}
import ca.uwaterloo.flix.util.ParOps

import java.lang.constant.ClassDesc


object CodeGen {

  /**
    * A unit of work for the thread pool: the classes of a family, the class of a function, or
    * the class of a closure.
    */
  private sealed trait Task

  private object Task {
    case class FamilyTask(gen: () => Iterable[JvmClass]) extends Task
    case class DefTask(defn: Def) extends Task
    case class CloTask(clo: Clo) extends Task
  }

  /** Emits JVM bytecode for `root`. */
  def run(root: Root)(implicit flix: Flix): BytecodeAst.Root = flix.phase("CodeGen") {
    implicit val r: Root = root

    // Types/classes required for Flix runtime.
    val requiredTypes = Set(
      SimpleType.Arrow(List(SimpleType.Bool), SimpleType.Object), // by resumptionWrappers
      SimpleType.Arrow(List(SimpleType.Char), SimpleType.Object), // by resumptionWrappers
      SimpleType.Arrow(List(SimpleType.Int8), SimpleType.Object), // by resumptionWrappers
      SimpleType.Arrow(List(SimpleType.Int16), SimpleType.Object), // by resumptionWrappers
      SimpleType.Arrow(List(SimpleType.Int32), SimpleType.Object), // by resumptionWrappers
      SimpleType.Arrow(List(SimpleType.Int64), SimpleType.Object), // by resumptionWrappers
      SimpleType.Arrow(List(SimpleType.Float32), SimpleType.Object), // by resumptionWrappers
      SimpleType.Arrow(List(SimpleType.Float64), SimpleType.Object), // by resumptionWrappers
      SimpleType.Arrow(List(SimpleType.Object), SimpleType.Object), // by resumptionWrappers
    )
    val allTypes = root.types ++ requiredTypes

    // Both the function interfaces and the closure abstract classes are derived from these.
    val erasedFunctionTypes = getErasedArrowsOf(allTypes)

    // Every family of classes other than the function and closure classes, as a thunk.
    //
    // A thunk runs on a worker of the thread pool, so it must not itself use `ParOps`: a worker
    // that waits for other workers takes a thread away from them, and can starve the pool.
    val families: List[() => Iterable[JvmClass]] = List(
      // Main class.
      () => root.getMain.map(main => GenMain.gen(main.sym)).toList,

      // Function interfaces and closure abstract classes.
      () => erasedFunctionTypes.map { case (args, result) => GenArrow.gen(args, result) },
      () => erasedFunctionTypes.map { case (args, result) => GenAbstractArrow.gen(args, result) },

      // Tag classes.
      () => root.enums.values.flatMap(getNullaryTagsOf).map(caze => GenNullaryTag.gen(caze.sym)),
      () => root.enums.values.flatMap(getTagsOf).toSet[List[ClassDesc]].toList.map(GenTag.gen),
      () => getExtensibleTagTypesOf(allTypes).map(GenExtTag.gen),

      // Tuple, struct, record, and lazy classes.
      () => getTupleTypesOf(allTypes).map(GenTuple.gen),
      () => root.structs.values.map(TypeDescs.structFields).toSet[List[ClassDesc]].toList.map(GenStruct.gen),
      () => getRecordExtendsOf(allTypes).map(GenRecordExtend.gen),
      () => getLazyTypesOf(allTypes).map(GenLazy.gen),

      // Anonymous classes, effect classes, and resumption wrappers.
      () => GenAnonymousClasses.gen(root.anonClasses.distinctBy(_.sym)),
      () => GenEffectClasses.gen(root.effects.values),
      () => TypeDescs.erasedTypes.map(GenResumptionWrapper.gen),

      // The fixed runtime classes. Each is a single class, so they share one thunk.
      () => List(
        GenTagged.gen(),
        GenExtTagged.gen(),
        GenRecord.gen(),
        GenRecordEmpty.gen(),
        GenUnit.gen(),
        GenFlixError.gen(),
        GenReifiedSourceLocation.gen(),
        GenHoleError.gen(),
        GenMatchError.gen(),
        GenCastError.gen(),
        GenUnhandledEffectError.gen(),
        GenHost.gen(),
        GenRegion.gen(),
        GenUncaughtExceptionHandler.gen(),
        GenResult.gen(),
        GenValue.gen(),
        GenFrame.gen(),
        GenThunk.gen(),
        GenSuspension.gen(),
        GenFrames.gen(),
        GenFramesCons.gen(),
        GenFramesNil.gen(),
        GenResumption.gen(),
        GenResumptionCons.gen(),
        GenResumptionNil.gen(),
        GenHandler.gen(),
        GenEffectCall.gen()
      )
    )

    // The families, the functions, and the closures are independent of each other, so a single
    // parallel pass generates all classes. The families come first: a few of them are far larger
    // than any function or closure class, so none of them must be left for last.
    val tasks: Iterable[Task] = families.view.map(Task.FamilyTask(_)) ++
      root.defs.values.view.map(Task.DefTask(_)) ++
      root.clos.values.view.map(Task.CloTask(_))

    val classes = ParOps.parFlatMap(tasks) {
      case Task.FamilyTask(gen) => gen()
      case Task.DefTask(defn) => List(GenFunAndClosureClasses.genFunctionClass(defn))
      case Task.CloTask(clo) => List(GenFunAndClosureClasses.genClosureClass(clo))
    }

    // The method that runs a test is on the function class of the test.
    val tests = ParOps.parAgg(root.defs.values, Map.empty[Symbol.DefnSym, BytecodeAst.Test])({
      case (acc, defn) if defn.ann.isTest =>
        val shim = GenFunAndClosureClasses.testShimMethod(defn.sym)
        acc + (defn.sym -> BytecodeAst.Test(shim.clazz, shim.name, defn.ann.isSkip))
      case (acc, _) => acc
    }, _ ++ _)
    val main = root.mainEntryPoint.map{
      case _ =>
        BytecodeAst.Def(GenMain.Desc, GenMain.MainMethod.name)
    }
    BytecodeAst.Root(classes, tests, main, root.sources)
  }(DebugNoOp())

  /** Returns the set of erased function types in `types` without searching recursively. */
  private def getErasedArrowsOf(types: Iterable[SimpleType]): Set[(List[ClassDesc], ClassDesc)] =
    types.foldLeft(Set.empty[(List[ClassDesc], ClassDesc)]) {
      case (acc, SimpleType.Arrow(args, result)) =>
        acc + ((args.map(TypeDescs.toErasedClassDesc), TypeDescs.toErasedClassDesc(result)))
      case (acc, _) => acc
    }

  /** Returns the nullary cases of `enm`, which each get their own singleton class. */
  private def getNullaryTagsOf(enm: Enum): Iterable[Case] =
    enm.cases.values.filter(_.tpes.isEmpty)

  /** Returns the erased term types of each non-nullary case in `enm`. */
  private def getTagsOf(enm: Enum): Set[List[ClassDesc]] =
    enm.cases.values.collect {
      case caze if caze.tpes.nonEmpty => caze.tpes.map(TypeDescs.toErasedClassDesc)
    }.toSet

  /** Returns the set of extensible tag types in `types` without searching recursively. */
  private def getExtensibleTagTypesOf(types: Iterable[SimpleType]): Set[List[ClassDesc]] =
    types.foldLeft(Set.empty[List[ClassDesc]]) {
      case (acc, SimpleType.ExtensibleExtend(_, targs, _)) =>
        acc + targs.map(TypeDescs.toErasedClassDesc)
      case (acc, _) => acc
    }

  /** Returns the set of tuple types in `types` without searching recursively. */
  private def getTupleTypesOf(types: Iterable[SimpleType]): Set[List[ClassDesc]] =
    types.foldLeft(Set.empty[List[ClassDesc]]) {
      case (acc, SimpleType.Tuple(elms)) =>
        acc + elms.map(TypeDescs.toErasedClassDesc)
      case (acc, _) => acc
    }

  /** Returns the set of record extend types in `types` without searching recursively. */
  private def getRecordExtendsOf(types: Iterable[SimpleType]): Set[ClassDesc] =
    types.foldLeft(Set.empty[ClassDesc]) {
      case (acc, SimpleType.RecordExtend(_, value, _)) =>
        acc + TypeDescs.toErasedClassDesc(value)
      case (acc, _) => acc
    }

  /** Returns the set of lazy types in `types` without searching recursively. */
  private def getLazyTypesOf(types: Iterable[SimpleType]): Set[ClassDesc] =
    types.foldLeft(Set.empty[ClassDesc]) {
      case (acc, SimpleType.Lazy(tpe)) => acc + TypeDescs.toErasedClassDesc(tpe)
      case (acc, _) => acc
    }

}
