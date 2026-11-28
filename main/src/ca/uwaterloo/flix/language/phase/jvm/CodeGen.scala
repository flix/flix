/*
 * Copyright 2017 Magnus Madsen
 * Copyright 2021 Jonathan Lindegaard Starup
 *
 * Use of this source code is governed by the Apache 2.0 license
 * that can be found in the LICENSE.md file.
 */

package ca.uwaterloo.flix.language.phase.jvm

import ca.uwaterloo.flix.api.Flix
import ca.uwaterloo.flix.language.ast.{BytecodeAst, SimpleType, SourceLocation}
import ca.uwaterloo.flix.language.ast.JvmAst.*
import ca.uwaterloo.flix.language.dbg.AstPrinter.DebugNoOp
import ca.uwaterloo.flix.language.jvm.ClassDescs
import ca.uwaterloo.flix.language.phase.jvm.classes.{GenAbstractArrow, GenArrow, GenCastError, GenEffectCall, GenExtTag, GenExtTagged, GenFlixError, GenFrame, GenFrames, GenFramesCons, GenFramesNil, GenHandler, GenHoleError, GenHost, GenLazy, GenMain, GenMatchError, GenNamespace, GenNullaryTag, GenRecord, GenRecordEmpty, GenRecordExtend, GenRegion, GenReifiedSourceLocation, GenResult, GenResumption, GenResumptionCons, GenResumptionNil, GenResumptionWrapper, GenStruct, GenSuspension, GenTag, GenTagged, GenThunk, GenTuple, GenUncaughtExceptionHandler, GenUnhandledEffectError, GenUnit, GenValue}
import ca.uwaterloo.flix.util.{InternalCompilerException, ParOps}

import java.lang.constant.ClassDesc


object CodeGen {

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

    // Generate function and closure classes. This is by far the largest family and it is generated
    // in parallel internally, so it gets the whole thread pool to itself before the other families.
    val functionAndClosureClasses = GenFunAndClosureClasses.gen(root.defs, root.clos)

    // A namespace class holds the shim methods of the namespace's tests, so only namespaces
    // with tests get one.
    val testDefs = root.defs.values.filter(_.ann.isTest).toList

    // Both the function interfaces and the closure abstract classes are derived from these.
    val erasedFunctionTypes = getErasedArrowsOf(allTypes)

    // Every other family of classes, as a thunk. The families are independent of each other, so
    // they are generated in parallel.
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

    // A namespace class has one method per test of its namespace, which makes it far larger than
    // any of the classes above, so each namespace class gets a thunk of its own. The namespaces
    // with the most tests come first, so that no large class is left for last.
    val namespaceFamilies: List[() => Iterable[JvmClass]] = testDefs.groupBy(_.sym.namespace).toList.sortBy {
      case (_, defs) => -defs.length
    }.map {
      case (ns, defs) => () => List(GenNamespace.gen(ns, defs.map(_.sym)))
    }

    val otherClasses = ParOps.parMap(namespaceFamilies ::: families)(family => family()).flatten

    val allClasses = functionAndClosureClasses ++ otherClasses
    val classMap = allClasses.map(clazz => clazz.name -> clazz).toMap

    // Check for duplicate JVM class names. Two classes with the same name collapse into one entry
    // of the map, so the names are only grouped when the map is smaller than the list.
    if (classMap.size != allClasses.length) {
      val duplicates = allClasses.groupBy(_.name).collect { case (name, classes) if classes.length > 1 => name }
      val names = duplicates.map(ClassDescs.internalNameOf).mkString(", ")
      throw InternalCompilerException(s"Duplicate JVM class names: $names", SourceLocation.Unknown)
    }

    val tests = testDefs.map {
      case defn =>
        val shim = GenNamespace.ShimMethod(defn.sym)
        defn.sym -> BytecodeAst.Test(shim.clazz, shim.name, defn.ann.isSkip)
    }.toMap
    val main = root.mainEntryPoint.map{
      case _ =>
        BytecodeAst.Def(GenMain.Desc, GenMain.MainMethod.name)
    }
    BytecodeAst.Root(classMap, tests, main, root.sources)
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
