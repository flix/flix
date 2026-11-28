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
import ca.uwaterloo.flix.util.InternalCompilerException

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

    val mainClass = root.getMain.map(main => GenMain.gen(main.sym)).toList

    // A namespace class holds the shim methods of the namespace's tests, so only namespaces
    // with tests get one.
    val testDefs = root.defs.values.filter(_.ann.isTest).toList
    val namespaceClasses = testDefs.groupBy(_.sym.namespace).map {
      case (ns, defs) => GenNamespace.gen(ns, defs.map(_.sym))
    }.toList

    // Generate function and closure classes.
    val functionAndClosureClasses = GenFunAndClosureClasses.gen(root.defs, root.clos).values.toList
    val erasedFunctionTypes = getErasedArrowsOf(allTypes)
    val functionInterfaces = erasedFunctionTypes.map { case (args, result) => GenArrow.gen(args, result) }
    val closureAbstractClasses = erasedFunctionTypes.map {
      case (args, result) => GenAbstractArrow.gen(args, result)
    }.toList

    val taggedAbstractClass = List(GenTagged.gen())
    val nullaryTagClasses = root.enums.values.flatMap(getNullaryTagsOf).toList.map(caze => GenNullaryTag.gen(caze.sym))
    val tagClasses = root.enums.values.flatMap(getTagsOf).toSet[List[ClassDesc]].toList.map(GenTag.gen)
    val extTaggedAbstractClass = List(GenExtTagged.gen())
    val extensibleTagClasses = getExtensibleTagTypesOf(allTypes).map(GenExtTag.gen).toList

    val tupleClasses = getTupleTypesOf(allTypes).map(GenTuple.gen).toList
    val structClasses = root.structs.values.map(TypeDescs.structFields).toSet[List[ClassDesc]].toList.map(GenStruct.gen)

    val recordInterfaces = List(GenRecord.gen())
    val recordEmptyClasses = List(GenRecordEmpty.gen())
    val recordExtendClasses = getRecordExtendsOf(allTypes).map(GenRecordExtend.gen).toList

    val lazyClasses = getLazyTypesOf(allTypes).map(GenLazy.gen).toList

    val anonClasses = GenAnonymousClasses.gen(root.anonClasses.distinctBy(_.sym))

    val unitClass = List(GenUnit.gen())

    val flixErrorClass = List(GenFlixError.gen())
    val rslClass = List(GenReifiedSourceLocation.gen())
    val holeErrorClass = List(GenHoleError.gen())
    val matchErrorClass = List(GenMatchError.gen())
    val castErrorClass = List(GenCastError.gen())
    val unhandledEffectErrorClass = List(GenUnhandledEffectError.gen())

    val hostClass = List(GenHost.gen())

    val regionClass = List(GenRegion.gen())

    val uncaughtExceptionHandlerClass = List(GenUncaughtExceptionHandler.gen())

    // Effect runtime classes.
    val resultInterface = List(GenResult.gen())
    val valueClass = List(GenValue.gen())
    val frameInterface = List(GenFrame.gen())
    val thunkAbstractClass = List(GenThunk.gen())
    val suspensionClass = List(GenSuspension.gen())
    val framesInterface = List(GenFrames.gen())
    val framesConsClass = List(GenFramesCons.gen())
    val framesNilClass = List(GenFramesNil.gen())
    val resumptionInterface = List(GenResumption.gen())
    val resumptionConsClass = List(GenResumptionCons.gen())
    val resumptionNilClass = List(GenResumptionNil.gen())
    val handlerInterface = List(GenHandler.gen())
    val effectCallClass = List(GenEffectCall.gen())
    val effectClasses = GenEffectClasses.gen(root.effects.values)
    val resumptionWrappers = TypeDescs.erasedTypes.map(GenResumptionWrapper.gen)

    val allClasses = List(
      mainClass,
      namespaceClasses,
      functionInterfaces,
      functionAndClosureClasses,
      closureAbstractClasses,
      taggedAbstractClass,
      nullaryTagClasses,
      tagClasses,
      extTaggedAbstractClass,
      extensibleTagClasses,
      tupleClasses,
      structClasses,
      recordInterfaces,
      recordEmptyClasses,
      recordExtendClasses,
      lazyClasses,
      anonClasses,
      unitClass,
      flixErrorClass,
      rslClass,
      holeErrorClass,
      matchErrorClass,
      castErrorClass,
      unhandledEffectErrorClass,
      hostClass,
      regionClass,
      uncaughtExceptionHandlerClass,
      resultInterface,
      valueClass,
      frameInterface,
      thunkAbstractClass,
      suspensionClass,
      framesInterface,
      framesConsClass,
      framesNilClass,
      resumptionInterface,
      resumptionConsClass,
      resumptionNilClass,
      handlerInterface,
      effectCallClass,
      effectClasses,
      resumptionWrappers
    ).flatten

    // Check for duplicate JVM class names.
    val duplicates = allClasses.groupBy(_.name).collect { case (name, classes) if classes.length > 1 => name }
    if (duplicates.nonEmpty) {
      val names = duplicates.map(ClassDescs.internalNameOf).mkString(", ")
      throw InternalCompilerException(s"Duplicate JVM class names: $names", SourceLocation.Unknown)
    }

    val classMap = allClasses.map(clazz => clazz.name -> clazz).toMap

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
