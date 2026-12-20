/*
 *  Copyright 2025 Chenhao Gao
 *
 * Use of this source code is governed by the Apache 2.0 license
 * that can be found in the LICENSE.md file.
 */
package ca.uwaterloo.flix.util

import ca.uwaterloo.flix.api.Flix
import ca.uwaterloo.flix.util.collection.ListMap
import org.scalatest.funsuite.AnyFunSuite

class TestListMap extends AnyFunSuite {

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

  test("ListMap.apply.01") {
    val lm = ListMap(1 -> List(1, 2), 2 -> List(3, 4))
    assert(lm.m == Map(1 -> List(1, 2), 2 -> List(3, 4)))
  }

  test("ListMap.apply.02") {
    val lm = ListMap(1 -> List(1, 2), 2 -> List(3, 4), 1 -> List(3, 4))
    assert(lm.m == Map(1 -> List(3, 4, 1, 2), 2 -> List(3, 4)))
  }

  test("ListMap.from.01") {
    val lm = ListMap.from((1, 2) :: (2, 3) :: Nil)
    assert(lm.m == Map(1 -> List(2), 2 -> List(3)))
  }

  test("ListMap.from.02") {
    val lm = ListMap.from((1, 2) :: (2, 3) :: (1, 3) :: Nil)
    assert(lm.m == Map(1 -> List(3, 2), 2 -> List(3)))
  }

  test("ListMap.map.01") {
    val lm = ListMap(1 -> List(1, 2), 2 -> List(3, 4))
    val res = lm.map {
      case (k, v) => k + v
    }
    assert(res == Iterable(2, 3, 5, 6))
  }

  test("ListMap.flatMap.01") {
    val lm = ListMap(1 -> List(1, 2), 2 -> List(3, 4))
    val res = lm.flatMap {
      case (k, v) => List(k + v)
    }
    assert(res == Iterable(2, 3, 5, 6))
  }

  test("ListMap.filter.01") {
    val lm = ListMap(1 -> List(1, 2, 3, 4), 2 -> List(1, 2, 3, 4), 3 -> List(1, 2, 3, 4), 4 -> List(1, 2, 3, 4))
    val res = lm.filter {
      case (k, v) => k == v
    }
    assert(res == ListMap(1 -> List(1), 2 -> List(2), 3 -> List(3), 4 -> List(4)))
  }

  test("ListMap.filter.02") {
    val lm = ListMap(1 -> List(1, 2, 3, 4), 2 -> List(1, 2, 3, 4), 3 -> List(1, 2, 3, 4), 4 -> List(1, 2, 3, 4))
    val res = lm.filter {
      case (k, v) => k <= v
    }
    assert(res == ListMap(1 -> List(1, 2, 3, 4), 2 -> List(2, 3, 4), 3 -> List(3, 4), 4 -> List(4)))
  }

  test("ListMap.filter.03") {
    val lm = ListMap(1 -> List(1, 2, 3, 4), 2 -> List(1, 2, 3, 4), 3 -> List(1, 2, 3, 4), 4 -> List(1, 2, 3, 4))
    val res = lm.filter {
      case (k, v) => k > v
    }
    assert(res == ListMap(2 -> List(1), 3 -> List(1, 2), 4 -> List(1, 2, 3)))
  }

  test("ListMap.foldLeft.01") {
    val lm = ListMap(1 -> List(1, 2), 2 -> List(3, 4))
    val res = lm.foldLeft(0) {
      case (acc, (k, v)) => acc + k + v
    }
    assert(res == 16)
  }

  test("ListMap.+.01") {
    val lm1 = ListMap(1 -> List(1, 2), 2 -> List(3, 4))
    val res = lm1 + (3, 5)
    assert(res == ListMap(1 -> List(1, 2), 2 -> List(3, 4), 3 -> List(5)))
  }

  test("ListMap.+.02") {
    val lm1 = ListMap(1 -> List(1, 2), 2 -> List(3, 4))
    val res = lm1 + (1, 1) + (1, 2) + (1, 3)
    assert(res == ListMap(1 -> List(3, 2, 1, 1, 2), 2 -> List(3, 4)))
  }

  test("ListMap.++.01") {
    val lm = ListMap(1 -> List(1, 2), 2 -> List(3, 4))
    val res = lm ++ (1 -> List(5, 6))
    assert(res == ListMap(1 -> List(5, 6, 1, 2), 2 -> List(3, 4)))
  }

  test("ListMap.++.02") {
    val lm1 = ListMap(1 -> List(1, 2), 2 -> List(3, 4))
    val lm2 = ListMap(1 -> List(5, 6), 2 -> List(7, 8))
    val res = lm1 ++ lm2
    assert(res == ListMap(1 -> List(5, 6, 1, 2), 2 -> List(7, 8, 3, 4)))
  }

  test("ListMap.-") {
    val lm = ListMap(1 -> List(1, 2), 2 -> List(3, 4))
    val res = lm - 1
    assert(res == ListMap(2 -> List(3, 4)))
  }

  test("ListMap.--") {
    val lm1 = ListMap(1 -> List(1, 2), 2 -> List(3, 4), 3 -> List(5, 6))
    val ks = 1 :: 2 :: Nil;
    val res = lm1 -- ks
    assert(res == ListMap(3 -> List(5, 6)))
  }

  test("ListMap.parMapValues.01") {
    for (threads <- List(1, 4)) {
      withThreads(threads) { implicit flix =>
        val lm = ListMap(1 -> List(1, 2), 2 -> List(3, 4), 3 -> Nil)
        assert(lm.parMapValues(_ * 10) == ListMap(1 -> List(10, 20), 2 -> List(30, 40), 3 -> Nil))
      }
    }
  }

  test("ListMap.parMapValues.02") {
    for (threads <- List(1, 4)) {
      withThreads(threads) { implicit flix =>
        assert(ListMap.empty[Int, Int].parMapValues(_ + 1) == ListMap.empty[Int, Int])
      }
    }
  }

  test("ListMap.parMapValueLists.01") {
    for (threads <- List(1, 4)) {
      withThreads(threads) { implicit flix =>
        val lm = ListMap(1 -> List(1, 2), 2 -> List(3, 4))
        assert(lm.parMapValueLists(_.reverse) == ListMap(1 -> List(2, 1), 2 -> List(4, 3)))
      }
    }
  }

  test("ListMap.invert.01") {
    assert(ListMap.empty.invert == ListMap.empty[Int, Int])
  }

  test("ListMap.invert.02") {
    val lm = ListMap(1 -> List(1, 2), 2 -> List(3, 4), 3 -> List(5, 6))
    assert(lm.invert == ListMap(1 -> List(1), 2 -> List(1), 3 -> List(2), 4 -> List(2), 5 -> List(3), 6 -> List(3)))
  }

  test("ListMap.invert.03") {
    val lm = ListMap(1 -> List(1, 2), 2 -> List(1, 3, 4), 3 -> List(1, 5, 6))
    assert(lm.invert == ListMap(1 -> List(1, 2, 3), 2 -> List(1), 3 -> List(2), 4 -> List(2), 5 -> List(3), 6 -> List(3)))
  }
}
