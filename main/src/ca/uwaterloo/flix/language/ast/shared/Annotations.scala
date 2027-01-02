/*
 * Copyright 2024 Holger Dal Mogensen
 *
 * Use of this source code is governed by the Apache 2.0 license
 * that can be found in the LICENSE.md file.
 */
package ca.uwaterloo.flix.language.ast.shared


/**
  * Companion object of [[Annotations]].
  */
object Annotations {
  /**
    * The empty sequence of annotations.
    */
  val Empty: Annotations = Annotations(Nil)
}

/**
  * A sequence of annotations.
  */
case class Annotations(annotations: List[Annotation]) {

  /**
    * Returns `true` if `this` sequence contains the `@CompileTest` annotation.
    */
  def isCompileTest: Boolean = annotations exists (_.isInstanceOf[Annotation.CompileTest])

  /**
    * Returns `true` if `this` sequence contains the `@DefaultHandler` annotation.
    */
  def isDefaultHandler: Boolean = annotations exists (_.isInstanceOf[Annotation.DefaultHandler])

  /**
    * Returns `true` if `this` sequence contains the `@Deprecated` annotation.
    */
  def isDeprecated: Boolean = annotations exists (_.isInstanceOf[Annotation.Deprecated])

  /**
    * Returns `true` if `this` sequence contains the `@DontInline` annotation.
    */
  def isDontInline: Boolean = annotations.exists(_.isInstanceOf[Annotation.DontInline])

  /**
    * Returns `true` if `this` sequence contains the `@Experimental` annotation.
    */
  def isExperimental: Boolean = annotations exists (_.isInstanceOf[Annotation.Experimental])

  /**
    * Returns `true` if `this` sequence contains the `@Inline` annotation.
    */
  def isInline: Boolean = annotations.exists(_.isInstanceOf[Annotation.Inline])

  /**
    * Returns `true` if `this` sequence contains the `@Lazy` annotation.
    */
  def isLazy: Boolean = annotations exists (_.isInstanceOf[Annotation.Lazy])

  /**
    * Returns `true` if `this` sequence contains the `@LazyWhenPure` annotation.
    */
  def isLazyWhenPure: Boolean = annotations exists (_.isInstanceOf[Annotation.LazyWhenPure])

  /**
    * Returns `true` if `this` sequence contains the `@LoweringTargetDatalog` annotation.
    */
  def isLoweringTargetDatalog: Boolean = annotations exists (_.isInstanceOf[Annotation.LoweringTargetDatalog])

  /**
    * Returns `true` if `this` sequence contains the `@LoweringTargetChannel` annotation.
    */
  def isLoweringTargetChannel: Boolean = annotations exists (_.isInstanceOf[Annotation.LoweringTargetChannel])

  /**
    * Optionally returns the limit of the `@MaxEffVars` annotation in `this` sequence.
    */
  def maxEffVars: Option[Int] = annotations.collectFirst {
    case Annotation.MaxEffVars(limit, _) => limit
  }

  /**
    * Returns `true` if `this` sequence contains the `@NoSubEff` annotation.
    */
  def isNoSubEff: Boolean = annotations exists (_.isInstanceOf[Annotation.NoSubEff])

  /**
    * Returns `true` if `this` sequence contains the `@Parallel` annotation.
    */
  def isParallel: Boolean = annotations exists (_.isInstanceOf[Annotation.Parallel])

  /**
    * Returns `true` if `this` sequence contains the `@ParallelWhenPure` annotation.
    */
  def isParallelWhenPure: Boolean = annotations exists (_.isInstanceOf[Annotation.ParallelWhenPure])

  /**
    * Returns `true` if `this` sequence contains the `@Skip` annotation.
    */
  def isSkip: Boolean = annotations exists (_.isInstanceOf[Annotation.Skip])

  /**
    * Returns `true` if `this` sequence contains the `@Test` annotation.
    */
  def isTest: Boolean = annotations exists (_.isInstanceOf[Annotation.Test])

  /**
    * Returns `true` if `this` sequence contains the `@Terminates` annotation.
    */
  def isTerminates: Boolean = annotations exists (_.isInstanceOf[Annotation.Terminates])

  /**
    * Returns `true` if `this` sequence contains the `@Tailrec` annotation.
    */
  def isTailRecursive: Boolean = annotations exists (_.isInstanceOf[Annotation.TailRecursive])

  /**
    * Returns `true` if `this` sequence contains the `@Unhandleable` annotation.
    */
  def isUnhandleable: Boolean = annotations exists (_.isInstanceOf[Annotation.Unhandleable])

  /**
    * Returns `true` if `this` sequence contains the `@Unused` annotation.
    */
  def isUnused: Boolean = annotations exists (_.isInstanceOf[Annotation.Unused])

}
