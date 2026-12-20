/*
 * Copyright 2026 Magnus Madsen
 *
 * Use of this source code is governed by the Apache 2.0 license
 * that can be found in the LICENSE.md file.
 */

package ca.uwaterloo.flix.util

import ca.uwaterloo.flix.api.Flix
import ca.uwaterloo.flix.util.collection.DeclMap
import org.scalatest.funsuite.AnyFunSuite

import java.util.concurrent.ConcurrentLinkedQueue
import scala.jdk.CollectionConverters.*

class TestDeclMap extends AnyFunSuite {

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
    * Returns the map `k1 -> 1, ..., kn -> n`.
    */
  private def mk(n: Int): DeclMap[String, Int] = DeclMap.from((1 to n).map(i => s"k$i" -> i))

  test("empty.01") {
    val m = DeclMap.empty[String, Int]
    assert(m.size == 0)
    assert(m.isEmpty)
    assert(!m.nonEmpty)
    assert(m.get("a").isEmpty)
    assert(!m.contains("a"))
    assert(m.keys.isEmpty)
    assert(m.values.isEmpty)
    assert(m.iterator.isEmpty)
    assert(m.toMap == Map.empty)
  }

  test("empty.02") {
    assert(DeclMap.from(List.empty[(String, Int)]).isEmpty)
  }

  test("from.01") {
    val m = DeclMap.from(List("a" -> 1, "b" -> 2, "c" -> 3))
    assert(m.size == 3)
    assert(m.nonEmpty)
    assert(m.get("a").contains(1))
    assert(m.get("b").contains(2))
    assert(m.get("c").contains(3))
    assert(m.get("d").isEmpty)
    assert(m("b") == 2)
    assert(m.contains("c"))
    assert(!m.contains("d"))
  }

  test("from.02") {
    // The entries are in insertion order.
    val m = DeclMap.from(List("c" -> 3, "a" -> 1, "b" -> 2))
    assert(m.keys.toList == List("c", "a", "b"))
    assert(m.values.toList == List(3, 1, 2))
    assert(m.iterator.toList == List("c" -> 3, "a" -> 1, "b" -> 2))
    assert(m.toList == List("c" -> 3, "a" -> 1, "b" -> 2))
  }

  test("from.03") {
    // The last value of a key wins, and the key keeps its first position.
    val m = DeclMap.from(List("a" -> 1, "b" -> 2, "a" -> 3))
    assert(m.size == 2)
    assert(m("a") == 3)
    assert(m.toList == List("a" -> 3, "b" -> 2))
  }

  test("from.04") {
    // An iterator has no known size, so the map has to grow.
    val m = DeclMap.from((1 to 10000).iterator.map(i => s"k$i" -> i))
    assert(m.size == 10000)
    assert((1 to 10000).forall(i => m.get(s"k$i").contains(i)))
    assert(m.get("k0").isEmpty)
    assert(m.get("k10001").isEmpty)
    assert(m.keys.toList == (1 to 10000).map(i => s"k$i").toList)
  }

  test("from.05") {
    val m = DeclMap.from((1 to 500).map(i => Colliding(i) -> i))
    assert(m.size == 500)
    assert((1 to 500).forall(i => m.get(Colliding(i)).contains(i)))
    assert(m.get(Colliding(0)).isEmpty)
    assert(m.get(Colliding(501)).isEmpty)
  }

  test("from.06") {
    // A key is found by an equal key that is another object.
    val m = DeclMap.from(List(new String("abc") -> 1))
    assert(m.get(new String("abc")).contains(1))
  }

  test("from.07") {
    // A value can be null.
    val m = DeclMap.from(List[(String, String)]("a" -> null, "b" -> "x"))
    assert(m.get("a").contains(null))
    assert(m.contains("a"))
  }

  test("apply.01") {
    assertThrows[NoSuchElementException] {
      mk(3)("k4")
    }
  }

  test("getOrElse.01") {
    val m = mk(3)
    assert(m.getOrElse("k2", 0) == 2)
    assert(m.getOrElse("k4", 0) == 0)
  }

  test("getOrElse.02") {
    // The default is not evaluated when the key is present.
    assert(mk(3).getOrElse("k2", throw new IllegalStateException()) == 2)
  }

  test("toMap.01") {
    assert(mk(100).toMap == (1 to 100).map(i => s"k$i" -> i).toMap)
  }

  test("mapValues.01") {
    val m = mk(100).mapValues(_ * 2)
    assert(m.toList == (1 to 100).map(i => s"k$i" -> i * 2).toList)
    assert(m.get("k7").contains(14))
  }

  test("mapValues.02") {
    // The source map is unchanged.
    val m = mk(100)
    m.mapValues(_ => 0)
    assert(m.values.toList == (1 to 100).toList)
  }

  test("parMapValues.01") {
    withOneAndManyThreads { implicit flix =>
      assert(DeclMap.empty[String, Int].parMapValues(_ + 1).isEmpty)
    }
  }

  test("parMapValues.02") {
    withOneAndManyThreads { implicit flix =>
      for (n <- 1 to 9) {
        assert(mk(n).parMapValues(_ * 2).toList == (1 to n).map(i => s"k$i" -> i * 2).toList)
      }
    }
  }

  test("parMapValues.03") {
    withOneAndManyThreads { implicit flix =>
      val m = mk(10000).parMapValues(i => s"v$i")
      assert(m.size == 10000)
      assert(m.toList == (1 to 10000).map(i => s"k$i" -> s"v$i").toList)
      assert((1 to 10000).forall(i => m.get(s"k$i").contains(s"v$i")))
    }
  }

  test("parMapValues.04") {
    // The source map is unchanged.
    withOneAndManyThreads { implicit flix =>
      val m = mk(1000)
      m.parMapValues(_ => 0)
      assert(m.values.toList == (1 to 1000).toList)
    }
  }

  test("parMapValues.05") {
    withOneAndManyThreads { implicit flix =>
      val m = DeclMap.from((1 to 500).map(i => Colliding(i) -> i)).parMapValues(i => -i)
      assert((1 to 500).forall(i => m.get(Colliding(i)).contains(-i)))
    }
  }

  test("parMapValues.06") {
    // A new value can be null.
    withOneAndManyThreads { implicit flix =>
      val m = mk(10).parMapValues(i => if (i == 3) null else s"v$i")
      assert(m.get("k3").contains(null))
      assert(m.get("k4").contains("v4"))
    }
  }

  test("parMapValues.07") {
    // An exception thrown by the function reaches the caller unchanged.
    withOneAndManyThreads { implicit flix =>
      val ex = new IllegalStateException("boom")
      val caught = intercept[IllegalStateException] {
        mk(1000).parMapValues(i => if (i == 500) throw ex else i)
      }
      assert(caught eq ex)
    }
  }

  test("parMapValues.08") {
    // The function is applied exactly once to every value.
    withOneAndManyThreads { implicit flix =>
      val seen = new ConcurrentLinkedQueue[Int]()
      mk(1000).parMapValues { i => seen.add(i); i }
      assert(seen.asScala.toList.sorted == (1 to 1000).toList)
    }
  }

  test("parMapValuesWithPriority.01") {
    withOneAndManyThreads { implicit flix =>
      val m = mk(1000).parMapValuesWithPriority(i => -i)(_ * 2)
      assert(m.toList == (1 to 1000).map(i => s"k$i" -> i * 2).toList)
    }
  }

  test("parMapValuesWithPriority.02") {
    // With one thread the values are visited in ascending priority order.
    withThreads(1) { implicit flix =>
      val seen = new ConcurrentLinkedQueue[Int]()
      mk(100).parMapValuesWithPriority(i => -i) { i => seen.add(i); i }
      assert(seen.asScala.toList == (1 to 100).reverse.toList)
    }
  }

  test("parMapValuesWithPriority.03") {
    // Values with the same priority are visited in the order of the map.
    withThreads(1) { implicit flix =>
      val seen = new ConcurrentLinkedQueue[Int]()
      mk(100).parMapValuesWithPriority(_ => 0) { i => seen.add(i); i }
      assert(seen.asScala.toList == (1 to 100).toList)
    }
  }

  test("parMapValuesWithPriority.04") {
    // A negative priority and a positive priority.
    withThreads(1) { implicit flix =>
      val seen = new ConcurrentLinkedQueue[Int]()
      DeclMap.from(List("a" -> 5, "b" -> -3, "c" -> 0, "d" -> Int.MinValue, "e" -> Int.MaxValue)).parMapValuesWithPriority(i => i) { i => seen.add(i); i }
      assert(seen.asScala.toList == List(Int.MinValue, -3, 0, 5, Int.MaxValue))
    }
  }

  test("filter.01") {
    val m = mk(100).filter((_, v) => v % 2 == 0)
    assert(m.size == 50)
    assert(m.toList == (1 to 100).filter(_ % 2 == 0).map(i => s"k$i" -> i).toList)
    assert(m.get("k2").contains(2))
    assert(m.get("k3").isEmpty)
  }

  test("filter.02") {
    val m = mk(100)
    assert(m.filter((_, _) => true) eq m)
  }

  test("filter.03") {
    assert(mk(100).filter((_, _) => false).isEmpty)
  }

  test("filter.04") {
    val m = mk(100).filter((k, _) => k.endsWith("7"))
    assert(m.keys.toList == List("k7", "k17", "k27", "k37", "k47", "k57", "k67", "k77", "k87", "k97"))
  }

  test("filter.05") {
    val m = DeclMap.from((1 to 500).map(i => Colliding(i) -> i)).filter((_, v) => v % 3 == 0)
    assert((1 to 500).forall(i => m.get(Colliding(i)) == (if (i % 3 == 0) Some(i) else None)))
  }

  test("filter.06") {
    // A filtered map can be filtered and mapped again.
    val m = mk(1000).filter((_, v) => v % 2 == 0).filter((_, v) => v % 3 == 0).mapValues(_ + 1)
    assert(m.toList == (1 to 1000).filter(_ % 6 == 0).map(i => s"k$i" -> (i + 1)).toList)
    assert(m.get("k6").contains(7))
    assert(m.get("k4").isEmpty)
  }

  test("concat.01") {
    // The new keys follow the keys of the left map.
    val m = DeclMap.from(List("a" -> 1, "b" -> 2)) ++ DeclMap.from(List("d" -> 4, "c" -> 3))
    assert(m.toList == List("a" -> 1, "b" -> 2, "d" -> 4, "c" -> 3))
    assert(m.get("c").contains(3))
  }

  test("concat.02") {
    // A key in both maps gets the value from the right map and keeps its position.
    val m = DeclMap.from(List("a" -> 1, "b" -> 2, "c" -> 3)) ++ DeclMap.from(List("d" -> 4, "b" -> 20))
    assert(m.toList == List("a" -> 1, "b" -> 20, "c" -> 3, "d" -> 4))
  }

  test("concat.03") {
    val m = mk(10)
    assert((m ++ DeclMap.empty[String, Int]) eq m)
    assert((DeclMap.empty[String, Int] ++ m) eq m)
  }

  test("concat.04") {
    // No key is new.
    val m = mk(100) ++ DeclMap.from(List("k7" -> 70, "k9" -> 90))
    assert(m.size == 100)
    assert(m("k7") == 70)
    assert(m("k9") == 90)
    assert(m("k8") == 8)
    assert(m.keys.toList == (1 to 100).map(i => s"k$i").toList)
  }

  test("concat.05") {
    // The result is much larger than the left map.
    val m = mk(10) ++ DeclMap.from((11 to 10000).map(i => s"k$i" -> i))
    assert(m.size == 10000)
    assert((1 to 10000).forall(i => m.get(s"k$i").contains(i)))
    assert(m.keys.toList == (1 to 10000).map(i => s"k$i").toList)
  }

  test("concat.06") {
    // The operands are unchanged.
    val m1 = mk(10)
    val m2 = DeclMap.from(List("k3" -> 30, "x" -> 0))
    m1 ++ m2
    assert(m1.toList == (1 to 10).map(i => s"k$i" -> i).toList)
    assert(m2.toList == List("k3" -> 30, "x" -> 0))
  }

  test("concat.07") {
    val m = mk(3) ++ List("k2" -> 20, "k4" -> 4)
    assert(m.toList == List("k1" -> 1, "k2" -> 20, "k3" -> 3, "k4" -> 4))
  }

  test("concat.08") {
    val m1 = DeclMap.from((1 to 300).map(i => Colliding(i) -> i))
    val m2 = DeclMap.from((200 to 500).map(i => Colliding(i) -> -i))
    val m = m1 ++ m2
    assert(m.size == 500)
    assert((1 to 500).forall(i => m.get(Colliding(i)).contains(if (i < 200) i else -i)))
  }

  test("plus.01") {
    val m = mk(3) + ("k4" -> 4)
    assert(m.toList == List("k1" -> 1, "k2" -> 2, "k3" -> 3, "k4" -> 4))
  }

  test("plus.02") {
    val m = mk(3) + ("k2" -> 20)
    assert(m.toList == List("k1" -> 1, "k2" -> 20, "k3" -> 3))
  }

  test("random.01") {
    // A random sequence of operations agrees with the standard map.
    withOneAndManyThreads { implicit flix =>
      val rnd = new scala.util.Random(42)
      for (_ <- 0 until 200) {
        var expected = Map.empty[Colliding, Int]
        var actual = DeclMap.empty[Colliding, Int]
        for (_ <- 0 until 20) {
          rnd.nextInt(5) match {
            case 0 =>
              val kvs = List.fill(rnd.nextInt(40))(Colliding(rnd.nextInt(200)) -> rnd.nextInt(1000))
              expected = expected ++ kvs
              actual = actual ++ kvs
            case 1 =>
              val kvs = List.fill(rnd.nextInt(40))(Colliding(rnd.nextInt(200)) -> rnd.nextInt(1000))
              expected = expected ++ kvs.toMap
              actual = actual ++ DeclMap.from(kvs)
            case 2 =>
              val d = 2 + rnd.nextInt(4)
              expected = expected.filter(kv => kv._2 % d != 0)
              actual = actual.filter((_, v) => v % d != 0)
            case 3 =>
              expected = expected.map(kv => kv._1 -> (kv._2 + 1))
              actual = actual.parMapValues(_ + 1)
            case _ =>
              val kv = Colliding(rnd.nextInt(200)) -> rnd.nextInt(1000)
              expected = expected + kv
              actual = actual + kv
          }
          assert(actual.size == expected.size)
          assert(actual.toMap == expected)
          assert((0 until 200).forall(i => actual.get(Colliding(i)) == expected.get(Colliding(i))))
        }
      }
    }
  }

}
