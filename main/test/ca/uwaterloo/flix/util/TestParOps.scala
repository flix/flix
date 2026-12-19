/*
 * Copyright 2026 Magnus Madsen
 *
 * Use of this source code is governed by the Apache 2.0 license
 * that can be found in the LICENSE.md file.
 */

package ca.uwaterloo.flix.util

import ca.uwaterloo.flix.api.Flix
import ca.uwaterloo.flix.util.collection.ListMap
import org.scalatest.funsuite.AnyFunSuite

import java.util.concurrent.ConcurrentLinkedQueue
import java.util.concurrent.atomic.AtomicInteger
import scala.collection.immutable
import scala.jdk.CollectionConverters.*

class TestParOps extends AnyFunSuite {

  /**
    * A key whose hash code is shared with many other keys.
    */
  private case class Colliding(n: Int) {
    override def hashCode(): Int = n % 7
  }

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

  test("parMapValues.Empty.01") {
    withOneAndManyThreads { implicit flix =>
      val m = Map.empty[String, Int]
      assert(ParOps.parMapValues(m)(_ + 1) == m)
    }
  }

  test("parMapValues.Small.01") {
    // Maps of up to four entries are not hash maps.
    withOneAndManyThreads { implicit flix =>
      for (n <- 1 to 4) {
        val m = (1 to n).map(i => s"k$i" -> i).toMap
        val expected = (1 to n).map(i => s"k$i" -> i * 2).toMap
        assert(ParOps.parMapValues(m)(_ * 2) == expected)
      }
    }
  }

  test("parMapValues.HashMap.01") {
    withOneAndManyThreads { implicit flix =>
      val m = (1 to 10_000).map(i => s"k$i" -> i).toMap
      val expected = (1 to 10_000).map(i => s"k$i" -> s"v$i").toMap
      assert(ParOps.parMapValues(m)(i => s"v$i") == expected)
    }
  }

  test("parMapValues.HashMap.02") {
    // The result looks up every key of the input.
    withOneAndManyThreads { implicit flix =>
      val m = (1 to 10_000).map(i => s"k$i" -> i).toMap
      val result = ParOps.parMapValues(m)(_ + 1)
      assert(result.size == m.size)
      assert(m.forall { case (k, v) => result.get(k).contains(v + 1) })
    }
  }

  test("parMapValues.Collisions.01") {
    withOneAndManyThreads { implicit flix =>
      val m = (1 to 500).map(i => Colliding(i) -> i).toMap
      val expected = (1 to 500).map(i => Colliding(i) -> -i).toMap
      assert(ParOps.parMapValues(m)(i => -i) == expected)
    }
  }

  test("parMapValues.SharedValue.01") {
    // Every key is mapped to the same object.
    withOneAndManyThreads { implicit flix =>
      val shared = List(1, 2, 3)
      val m = (1 to 1_000).map(i => i -> shared).toMap
      val expected = (1 to 1_000).map(i => i -> 3).toMap
      assert(ParOps.parMapValues(m)(_.length) == expected)
    }
  }

  test("parMapValues.Identity.01") {
    withOneAndManyThreads { implicit flix =>
      val m = (1 to 1_000).map(i => s"k$i" -> s"v$i").toMap
      assert(ParOps.parMapValues(m)(identity) == m)
    }
  }

  test("parMapValues.Null.01") {
    // A value can be null, and so can a new value.
    withOneAndManyThreads { implicit flix =>
      val m = Map[String, String]("a" -> null, "b" -> "x", "c" -> "y")
      val expected = Map[String, String]("a" -> "was null", "b" -> null, "c" -> "y")
      assert(ParOps.parMapValues(m)(v => if (v == null) "was null" else if (v == "x") null else v) == expected)
    }
  }

  test("parMapValues.Once.01") {
    // The function is applied to every value exactly once.
    withOneAndManyThreads { implicit flix =>
      val m = (1 to 1_000).map(i => i -> i).toMap
      val seen = new ConcurrentLinkedQueue[Int]()
      ParOps.parMapValues(m) { v => seen.add(v); v }
      assert(seen.asScala.toList.sorted == (1 to 1_000).toList)
    }
  }

  test("parMapValues.ListMap.01") {
    // The result of an insertion-ordered map has the same order.
    withOneAndManyThreads { implicit flix =>
      val m = immutable.ListMap.from((1 to 100).reverse.map(i => s"k$i" -> i))
      val expected = (1 to 100).reverse.map(i => s"k$i" -> i * 2).toList
      assert(ParOps.parMapValues(m)(_ * 2).toList == expected)
    }
  }

  test("parMapValues.VectorMap.01") {
    withOneAndManyThreads { implicit flix =>
      val m = immutable.VectorMap.from((1 to 100).reverse.map(i => s"k$i" -> i))
      val expected = (1 to 100).reverse.map(i => s"k$i" -> i * 2).toList
      assert(ParOps.parMapValues(m)(_ * 2).toList == expected)
    }
  }

  test("parMapValues.TreeMap.01") {
    withOneAndManyThreads { implicit flix =>
      val m = immutable.TreeMap.from((1 to 100).map(i => i -> s"v$i"))
      val expected = (1 to 100).map(i => i -> i.toString.length).toList
      assert(ParOps.parMapValues(m)(_.length - 1).toList == expected)
    }
  }

  test("parMapValues.Exception.01") {
    // An exception thrown by the function reaches the caller.
    withOneAndManyThreads { implicit flix =>
      val m = (1 to 100).map(i => i -> i).toMap
      assertThrows[IllegalStateException] {
        ParOps.parMapValues(m)(v => if (v == 50) throw new IllegalStateException() else v)
      }
    }
  }

  test("parMapValuesWithPriority.01") {
    withOneAndManyThreads { implicit flix =>
      val m = (1 to 10_000).map(i => s"k$i" -> i).toMap
      val expected = (1 to 10_000).map(i => s"k$i" -> i * 3).toMap
      assert(ParOps.parMapValuesWithPriority[String, Int, Int](m, v => -v)(_ * 3) == expected)
    }
  }

  test("parMapValuesWithPriority.Once.01") {
    withOneAndManyThreads { implicit flix =>
      val m = (1 to 1_000).map(i => i -> i).toMap
      val calls = new AtomicInteger(0)
      val result = ParOps.parMapValuesWithPriority[Int, Int, Int](m, v => v % 10) { v => calls.incrementAndGet(); v }
      assert(result == m)
      assert(calls.get() == 1_000)
    }
  }

  test("parMapValuesWithPriority.Order.01") {
    // A single thread processes the values in ascending priority order.
    withThreads(1) { implicit flix =>
      val m = (1 to 1_000).map(i => s"k$i" -> i).toMap
      val seen = new ConcurrentLinkedQueue[Int]()
      ParOps.parMapValuesWithPriority[String, Int, Int](m, v => -v) { v => seen.add(v); v }
      assert(seen.asScala.toList == (1 to 1_000).reverse.toList)
    }
  }

  test("parMapValueList.01") {
    withOneAndManyThreads { implicit flix =>
      val m = ListMap((1 to 1_000).map(i => s"k$i" -> List(i, i + 1)).toMap)
      val expected = ListMap((1 to 1_000).map(i => s"k$i" -> List(i * 2, (i + 1) * 2)).toMap)
      assert(ParOps.parMapValueList(m)(_ * 2) == expected)
    }
  }

  test("parMapValueList2.01") {
    withOneAndManyThreads { implicit flix =>
      val m = ListMap((1 to 1_000).map(i => s"k$i" -> List(i, i + 1)).toMap)
      val expected = ListMap((1 to 1_000).map(i => s"k$i" -> List(i + 1, i)).toMap)
      assert(ParOps.parMapValueList2(m)((l: List[Int]) => l.reverse) == expected)
    }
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
