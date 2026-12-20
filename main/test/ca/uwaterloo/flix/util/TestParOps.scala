/*
 * Copyright 2026 Magnus Madsen
 *
 * Use of this source code is governed by the Apache 2.0 license
 * that can be found in the LICENSE.md file.
 */

package ca.uwaterloo.flix.util

import ca.uwaterloo.flix.api.Flix
import org.scalatest.funsuite.AnyFunSuite

class TestParOps extends AnyFunSuite {

  /**
    * Runs `test` with a Flix instance that has `threads` threads.
    */
  private def withThreads(threads: Int)(test: Flix => Unit): Unit = {
    val flix = new Flix()
    flix.setOptions(flix.options.copy(threads = threads))
    flix.threadPool = new ThreadPool(threads)
    try {
      test(flix)
    } finally {
      flix.threadPool.shutdown()
    }
  }

  /**
    * Runs `test` single-threaded and multi-threaded.
    */
  private def withOneAndManyThreads(test: Flix => Unit): Unit = {
    withThreads(1)(test)
    withThreads(4)(test)
  }

  /**
    * Returns the nodes reachable from `init` in the graph `next`.
    */
  private def reachable(init: Set[Int], next: Int => Set[Int]): Set[Int] = {
    var reach = init
    var todo = init.toList
    while (todo.nonEmpty) {
      val fresh = next(todo.head) -- reach
      reach = reach ++ fresh
      todo = fresh.toList ::: todo.tail
    }
    reach
  }

  test("parReach.Empty.01") {
    withOneAndManyThreads { implicit flix =>
      assert(ParOps.parReach[Int](Set.empty, _ => Set(1)) == Set.empty)
    }
  }

  test("parReach.NoSuccessors.01") {
    withOneAndManyThreads { implicit flix =>
      assert(ParOps.parReach[Int](Set(1, 2, 3), _ => Set.empty) == Set(1, 2, 3))
    }
  }

  test("parReach.Chain.01") {
    // A chain has one node per iteration.
    withOneAndManyThreads { implicit flix =>
      val next = (n: Int) => if (n < 500) Set(n + 1) else Set.empty[Int]
      assert(ParOps.parReach(Set(0), next) == (0 to 500).toSet)
    }
  }

  test("parReach.Cycle.01") {
    withOneAndManyThreads { implicit flix =>
      val next = (n: Int) => Set((n + 1) % 100)
      assert(ParOps.parReach(Set(42), next) == (0 until 100).toSet)
    }
  }

  test("parReach.Unreachable.01") {
    // The even numbers are not reachable from an odd one.
    withOneAndManyThreads { implicit flix =>
      val next = (n: Int) => if (n + 2 < 1_000) Set(n + 2) else Set.empty[Int]
      assert(ParOps.parReach(Set(1), next) == (1 until 1_000 by 2).toSet)
    }
  }

  test("parReach.SharedSuccessors.01") {
    // Many nodes of one iteration reach the same nodes in the next.
    withOneAndManyThreads { implicit flix =>
      val next = (n: Int) => if (n < 5_000) Set(n + 1, n + 2, n + 3, 2 * n) else Set.empty[Int]
      val init = Set(1, 2, 3)
      assert(ParOps.parReach(init, next) == reachable(init, next))
    }
  }

}