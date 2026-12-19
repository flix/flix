/*
 * Copyright 2017 Magnus Madsen
 *
 * Use of this source code is governed by the Apache 2.0 license
 * that can be found in the LICENSE.md file.
 */

package ca.uwaterloo.flix.util

import ca.uwaterloo.flix.api.Flix
import ca.uwaterloo.flix.util.collection.ListMap

import java.util.concurrent.{ConcurrentHashMap, CountDownLatch}
import java.util.concurrent.atomic.{AtomicInteger, AtomicReference}
import scala.collection.immutable.ArraySeq
import scala.collection.mutable.ArrayBuffer
import scala.jdk.CollectionConverters.*
import scala.reflect.ClassTag

/**
  * Parallel versions of common operations — `map`, aggregation, and reachability —
  * that run on the compiler's shared thread pool. Each operation falls back to a sequential
  * implementation when the compiler runs single-threaded.
  *
  * == Scheduling ==
  *
  * All operations are built on [[parFold]], which schedules at most one task per thread and lets
  * the tasks claim work items from a shared counter. This keeps the number of tasks handed to the
  * pool small even for phases with many thousands of tiny work items, and balances the work
  * dynamically across the threads.
  *
  * == Exception Handling ==
  *
  * The user-supplied functions (e.g. `f`, `seq`, `comb`, and `next`) may throw — in the compiler
  * almost always an [[InternalCompilerException]], which the top-level driver in [[Flix]] catches
  * to produce a crash report. Because these functions run on worker threads rather than on the
  * calling thread, [[parFold]] is careful to propagate a thrown exception back to the caller
  * *unchanged*, preserving its original type, message, and source location, so that the crash
  * handler still recognizes it. When several tasks fail concurrently, we rethrow the first
  * exception and attach the rest to it as suppressed exceptions, so that none are silently lost.
  */
object ParOps {

  /**
    * Applies the function `f` to every element of `xs` in parallel.
    */
  def parMap[A, B: ClassTag](xs: Iterable[A])(f: A => B)(implicit flix: Flix): Iterable[B] = {
    // Just map if we're single-threaded.
    if (singleThreaded) {
      return xs.map(f)
    }

    // Copy the input into an array (for O(1) indexing) and construct a new empty array to hold the result.
    val in = xs.toArray[Any]
    val out: Array[B] = new Array(in.length)

    // Compute every element in parallel. The (unit) accumulators are irrelevant.
    parFold(in.length, ())((_, i) => out(i) = f(in(i).asInstanceOf[A]))

    out
  }

  /**
    * Applies the function `f` to every element of `xs` in parallel and returns all the results.
    *
    * The results are in no particular order: every task collects the results of the elements
    * that it claims.
    */
  def parFlatMap[A, B](xs: Iterable[A])(f: A => IterableOnce[B])(implicit flix: Flix): Seq[B] = {
    // Just flat map if we're single-threaded.
    if (singleThreaded) {
      return xs.iterator.flatMap(f).toVector
    }

    val in = xs.toArray[Any]
    val partials = parFold(in.length, Vector.newBuilder[B])((acc, i) => acc ++= f(in(i).asInstanceOf[A]))
    partials.foldLeft(Vector.newBuilder[B])((acc, partial) => acc ++= partial.result()).result()
  }

  /**
    * Applies the function `f` to every element of `xs` in parallel.
    *
    * The elements are scheduled in ascending `priorityOf` order, i.e. the element with the smallest
    * `priorityOf` value is started first. Pass e.g. negated sizes to start work early on the biggest
    * tasks and thus increase throughput.
    */
  def parMapWithPriority[A: ClassTag, B: ClassTag](xs: Iterable[A], priorityOf: A => Int)(f: A => B)(implicit flix: Flix): Iterable[B] = {
    val arr = sortByPriority(xs.toArray, priorityOf)
    parMap(ArraySeq.unsafeWrapArray(arr))(f)
  }

  /**
    * Applies the function `f` to every value of the map `m` in parallel.
    *
    * The result has the structure of `m` (see [[withValues]]).
    */
  def parMapValues[K, A, B](m: Map[K, A])(f: A => B)(implicit flix: Flix): Map[K, B] = {
    val (keys, in) = entriesOf(m)
    val out = new Array[Any](in.length)
    parForeachIndex(in.length)(i => out(i) = f(in(i).asInstanceOf[A]))
    withValues(m, keys, out)
  }

  /**
    * Applies the function `f` to every value of the map `m` in parallel.
    *
    * The values are scheduled in ascending `priorityOf` order, i.e. the value with the smallest
    * `priorityOf` value is started first. Pass e.g. negated sizes to start work early on the biggest
    * tasks and thus increase throughput.
    */
  def parMapValuesWithPriority[K, A, B](m: Map[K, A], priorityOf: A => Int)(f: A => B)(implicit flix: Flix): Map[K, B] = {
    val (keys, in) = entriesOf(m)

    // The indices of the values, in ascending priority order.
    val order = sortByPriority[Int](Array.range(0, in.length), i => priorityOf(in(i).asInstanceOf[A]))

    val out = new Array[Any](in.length)
    parForeachIndex(order.length) { j =>
      val i = order(j)
      out(i) = f(in(i).asInstanceOf[A])
    }
    withValues(m, keys, out)
  }

  /**
    * Returns the keys and the values of `m` as two arrays, both in the iteration order of `m`.
    */
  private def entriesOf[K, A](m: Map[K, A]): (Array[Any], Array[Any]) = {
    val keys = new Array[Any](m.size)
    val values = new Array[Any](m.size)
    var i = 0
    m.foreachEntry { (k, v) =>
      keys(i) = k
      values(i) = v
      i += 1
    }
    (keys, values)
  }

  /**
    * Returns the map that maps `keys(i)` to `values(i)` for every `i`, where `keys` are the keys
    * of `m` in the iteration order of `m`.
    *
    * == Performance ==
    *
    * The result is built with `transform`, which keeps the structure of `m` and replaces its
    * values. For a hash map that structure is the trie together with the hash of every key. A map
    * built from scratch has to hash every key again and find its place in the trie, on keys that
    * have long left the cache, and it does so on the calling thread while the thread pool is idle.
    *
    * `transform` is not specified to visit the entries in iteration order. So we check, by
    * reference, that every key it visits is the key we expect, and build the map from scratch
    * if one is not.
    */
  private def withValues[K, A, B](m: Map[K, A], keys: Array[Any], values: Array[Any]): Map[K, B] = {
    var i = 0
    var inOrder = true
    val result = m.transform { (k, _) =>
      if (i < keys.length && (keys(i).asInstanceOf[AnyRef] eq k.asInstanceOf[AnyRef])) {
        val v = values(i).asInstanceOf[B]
        i += 1
        v
      } else {
        inOrder = false
        null.asInstanceOf[B]
      }
    }

    if (inOrder && i == keys.length) {
      result
    } else {
      val builder = Map.newBuilder[K, B]
      builder.sizeHint(keys.length)
      var j = 0
      while (j < keys.length) {
        builder += keys(j).asInstanceOf[K] -> values(j).asInstanceOf[B]
        j += 1
      }
      builder.result()
    }
  }

  /**
    * Applies `f` to every index in `0 until size`, in parallel.
    */
  private def parForeachIndex(size: Int)(f: Int => Unit)(implicit flix: Flix): Unit = {
    // Just loop if we're single-threaded.
    if (singleThreaded) {
      var i = 0
      while (i < size) {
        f(i)
        i += 1
      }
    } else {
      parFold(size, ())((_, i) => f(i))
    }
  }

  /**
    * Returns the elements of `arr` in ascending `priorityOf` order. The sort is stable.
    *
    * Example:
    * Given the elements `a`, `b`, and `c` where `priorityOf` returns `0` for `a` and `-9` for `b` and `c`:
    *
    * {{{
    *   arr    = [a, b, c]
    *   keys   = [(0, 0), (-9, 1), (-9, 2)]    // each (priority, index) pair is packed into a Long
    *   sorted = [(-9, 1), (-9, 2), (0, 0)]
    *   result = [b, c, a]
    * }}}
    *
    * The elements `b` and `c` have the same key and keep their original order.
    *
    * Performance: We evaluate `priorityOf` once per element and sort the keys as primitives. Sorting the
    * elements with an ordering derived from `priorityOf` evaluates it twice per comparison, and every
    * evaluation has to follow the references from the element to its key.
    */
  private def sortByPriority[A: ClassTag](arr: Array[A], priorityOf: A => Int): Array[A] = {
    val n = arr.length

    // We pack the key into the upper 32 bits and the index into the lower 32 bits.
    // The index breaks ties between equal keys, so the sort is stable.
    val keys = new Array[Long](n)
    var i = 0
    while (i < n) {
      keys(i) = (priorityOf(arr(i)).toLong << 32) | i.toLong
      i += 1
    }
    java.util.Arrays.sort(keys)

    val result = new Array[A](n)
    i = 0
    while (i < n) {
      result(i) = arr(keys(i).toInt)
      i += 1
    }
    result
  }

  /**
    * Applies the function `f` to every value of the map `m` in parallel.
    *
    * f will be applied to each value in the list.
    */
  def parMapValueList[K, A, B](m: ListMap[K, A])(f: A => B)(implicit flix: Flix): ListMap[K, B] =
    ListMap(parMapValues(m.m)(_.map(f)))

  /**
    * Applies the function `f` to every value of the map `m` in parallel.
    *
    * f will be applied to the list of values.
    */
  def parMapValueList2[K, A, B](m: ListMap[K, A])(f: List[A] => List[B])(implicit flix: Flix): ListMap[K, B] =
    ListMap(parMapValues(m.m)(f))

  /**
    * Aggregates the result of applying `seq` and `comb` to `xs`.
    *
    * Every task folds the elements it claims with `seq` (starting from `z`), and the resulting
    * partial results are then combined with `comb` on the calling thread.
    *
    * == Contract ==
    *
    * The elements are partitioned across the tasks nondeterministically (see [[parFold]]), so the
    * result is only well-defined if:
    *
    *   - `comb` is associative '''and commutative''', and `z` is its neutral element, and
    *   - `seq(comb(s1, s2), x) == comb(s1, seq(s2, x))`, i.e. folding an element into an
    *     accumulator with `seq` agrees with combining it in with `comb`.
    *
    * In particular, the order in which the elements reach `seq` is unspecified. This is a stronger
    * requirement than that of e.g. `Iterable.aggregate`, which preserves the order of the elements
    * and hence only needs `comb` to be associative. It is met by e.g. set union and by merging maps
    * with pairwise disjoint keys, but not by e.g. list concatenation.
    */
  def parAgg[A: ClassTag, S](xs: Iterable[A], z: => S)(seq: (S, A) => S, comb: (S, S) => S)(implicit flix: Flix): S = {
    // Just fold if we're single-threaded.
    if (singleThreaded) {
      return xs.foldLeft(z)(seq)
    }

    // Case 1: The iterable `xs` is empty. We simply return the neutral element z.
    if (xs.isEmpty) {
      return z
    }

    // Case 2: We convert `xs` to an array, fold it in parallel, and combine the partial results.
    // There is at least one partial result since `xs` is non-empty.
    val a = xs.toArray
    parFold(a.length, z)((acc, i) => seq(acc, a(i))).reduce(comb)
  }

  /**
    * Computes the set of reachables Ts starting from `init` and using the `next` function.
    *
    * == Performance ==
    *
    * The tasks share one concurrent set of the Ts reached so far, and a T belongs to the task
    * that is the first to add it. This leaves the calling thread with nothing to do between two
    * iterations but to copy the newly reached Ts into an array.
    *
    * Had every task instead returned the set of Ts it found, the calling thread would have to
    * merge these sets, remove the Ts that were already reachable, and add the rest to the
    * reachable set: three operations on immutable sets per iteration, all while the thread pool
    * is idle.
    */
  def parReach[T](init: Set[T], next: T => Set[T])(implicit flix: Flix): scala.collection.Set[T] = {
    if (singleThreaded) {
      return seqReach(init, next)
    }

    // The reachable Ts. Shared by the tasks.
    val reach = ConcurrentHashMap.newKeySet[T]()
    init.foreach(reach.add)

    // The reachable Ts discovered in the last iteration.
    var delta = init.toArray[Any]

    // Iterate until the fixpoint is reached.
    while (delta.nonEmpty) {
      // Every task collects the Ts that it is the first to reach.
      val a = delta
      val partials = parFold(a.length, new ArrayBuffer[Any]()) { (acc, i) =>
        next(a(i).asInstanceOf[T]).foreach(t => if (reach.add(t)) acc += t)
        acc
      }

      // The Ts discovered in this iteration. None of them was reachable before it, and no two
      // tasks have collected the same T.
      val newDelta = new Array[Any](partials.foldLeft(0)(_ + _.length))
      var offset = 0
      for (partial <- partials) {
        partial.copyToArray(newDelta, offset)
        offset += partial.length
      }
      delta = newDelta
    }

    // Return the set of reachable Ts. No task is running anymore, so the set no longer changes.
    reach.asScala
  }

  /**
    * Folds the indices `0 until size` in parallel and returns the partial results.
    *
    * Schedules `min(threads, size)` tasks on the thread pool. Each task starts from its own `z` and
    * repeatedly claims the next unclaimed index from a shared counter and folds it into its
    * accumulator with `step`. Returns the final accumulator of every task (in no particular order).
    *
    * Claiming indices from a shared counter balances the work dynamically across the tasks, and
    * bounds the number of tasks handed to the pool by the number of threads rather than by `size`.
    * The latter keeps the scheduling overhead low even for many tiny work items.
    *
    * The price of dynamic balancing is that '''which''' indices end up in '''which''' accumulator
    * is nondeterministic: it depends on the timing of the tasks. Callers must therefore treat each
    * index independently (as [[parMap]] does, writing to a distinct slot per index), fold with an
    * operation whose result does not depend on how the indices are grouped and ordered (as
    * [[parAgg]] does; see its contract), or use the accumulators only as a whole (as [[parReach]]
    * does, which concatenates them).
    */
  private def parFold[S](size: Int, z: => S)(step: (S, Int) => S)(implicit flix: Flix): List[S] = {
    // The number of tasks: at most one per thread, and never more than there are indices.
    val tasks = math.min(flix.options.threads, size)
    if (tasks == 0) {
      return Nil
    }

    // The next unclaimed index.
    val next = new AtomicInteger(0)

    // The partial result of every task.
    val partials = new Array[Any](tasks)

    // Construct a new count down latch to track the number of tasks.
    val latch = new CountDownLatch(tasks)

    // Holds the first thrown exception (if any). Any subsequent exceptions are attached to it
    // as suppressed exceptions so that none are silently lost.
    val exception = new AtomicReference[Throwable](null)

    for (t <- 0 until tasks) {
      flix.threadPool.execute(() => {
        try {
          var acc = z
          var i = next.getAndIncrement()
          while (i < size) {
            acc = step(acc, i)
            i = next.getAndIncrement()
          }
          partials(t) = acc
        } catch {
          case ex: Throwable =>
            // Keep the first exception; record any later ones as suppressed.
            if (!exception.compareAndSet(null, ex)) exception.get().addSuppressed(ex)
        } finally {
          latch.countDown()
        }
      })
    }

    // Await all tasks to finish.
    latch.await()

    // Rethrow the first exception (if any).
    val ex = exception.get()
    if (ex != null) throw ex

    partials.toList.asInstanceOf[List[S]]
  }

  /**
    * Returns true if the compiler is running on a single thread.
    */
  private def singleThreaded(implicit flix: Flix): Boolean = flix.options.threads == 1

  /**
    * Computes the set of reachables Ts starting from `init` and using the `next` function.
    */
  private def seqReach[T](init: Set[T], next: T => Set[T]): Set[T] = {
    // A mutable variable that holds the currently reachable Ts.
    var reach = init

    // A mutable variable that holds the reachable Ts discovered in the last iteration.
    var delta = init

    // Iterate until the fixpoint is reached.
    while (delta.nonEmpty) {
      val newReach = delta.flatMap(next)

      // Update delta and reach.
      delta = newReach -- reach
      reach = reach ++ delta
    }

    // Return the set of reachable Ts.
    reach
  }
}
