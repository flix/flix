/*
 * Copyright 2026 Magnus Madsen
 *
 * Use of this source code is governed by the Apache 2.0 license
 * that can be found in the LICENSE.md file.
 */
package ca.uwaterloo.flix.util.collection

import ca.uwaterloo.flix.api.Flix
import ca.uwaterloo.flix.util.ParOps

import scala.collection.immutable.ArraySeq

/**
  * Companion object for the [[DeclMap]] class.
  */
object DeclMap {

  /**
    * The empty map.
    */
  private val Empty: DeclMap[Any, Nothing] = new DeclMap(new Array[AnyRef](0), new Array[AnyRef](0), new Array[Int](2 * slots(0)))

  /**
    * Returns the empty map.
    */
  def empty[K, V]: DeclMap[K, V] = Empty.asInstanceOf[DeclMap[K, V]]

  /**
    * Returns a map with the given key-value pairs, in the given order.
    *
    * If a key occurs more than once, its last value wins and it keeps its first position.
    */
  def from[K, V](kvs: IterableOnce[(K, V)]): DeclMap[K, V] = {
    val hint = kvs.knownSize
    var cap = if (hint > 0) hint else 16
    var ks = new Array[AnyRef](cap)
    var vs = new Array[AnyRef](cap)
    var t = new Array[Int](2 * slots(cap))
    var n = 0
    val it = kvs.iterator
    while (it.hasNext) {
      val kv = it.next()
      val k = kv._1.asInstanceOf[AnyRef]
      val v = kv._2.asInstanceOf[AnyRef]
      val h = mix(k.hashCode())
      val i = probe(ks, t, k, h)
      if (i >= 0) {
        vs(i) = v
      } else {
        if (n == cap) {
          cap = 2 * cap
          ks = java.util.Arrays.copyOf(ks, cap)
          vs = java.util.Arrays.copyOf(vs, cap)
          t = rehash(t, 2 * slots(cap))
        }
        ks(n) = k
        vs(n) = v
        n += 1
        insert(t, h, n)
      }
    }
    if (n == 0) return empty
    if (n < cap) {
      ks = java.util.Arrays.copyOf(ks, n)
      vs = java.util.Arrays.copyOf(vs, n)
      if (t.length != 2 * slots(n)) t = rehash(t, 2 * slots(n))
    }
    new DeclMap(ks, vs, t)
  }

  /**
    * Spreads the given hash code over all 32 bits, so that the low bits index the table well.
    */
  private def mix(h0: Int): Int = {
    val h = (h0 ^ (h0 >>> 16)) * 0x9E3779B9
    h ^ (h >>> 15)
  }

  /**
    * Returns the number of table slots for `n` entries: a power of two that keeps the table at most half full.
    */
  private def slots(n: Int): Int = {
    var c = 8
    while (c < 2 * n) {
      c <<= 1
    }
    c
  }

  /**
    * Probes the table `t`, whose entries point into the key array `ks`, for the key `k`.
    *
    * Returns the index of the entry of `k`, or `-1` if the key is absent.
    *
    * `h` must be the mixed hash of `k`, i.e. `mix(k.hashCode())`. It is a parameter so that a
    * caller that already has the hash, e.g. from another table, does not compute it again.
    *
    * The probe starts at slot `h & mask`, where `mask` is the number of slots minus one. It moves
    * to the next slot each time, and from the last slot to slot 0. At each slot:
    *
    *  - If the slot is empty, the key is absent.
    *  - If the slot has another hash, the probe moves on. The key of the slot is not read.
    *  - If the slot has the hash `h`, its key is compared with `k`. The probe ends if they are
    *    equal and moves on if they are not.
    *
    * The table is at most half full, so the probe always reaches an empty slot.
    */
  private def probe(ks: Array[AnyRef], t: Array[Int], k: AnyRef, h: Int): Int = {
    val mask = (t.length >> 1) - 1
    var i = h & mask
    while (true) {
      val e = t((i << 1) + 1)
      if (e == 0) return -1
      if (t(i << 1) == h) {
        val kk = ks(e - 1)
        if ((kk eq k) || kk.equals(k)) return e - 1
      }
      i = (i + 1) & mask
    }
    -1
  }

  /**
    * Adds an entry to the table `t`: `h` is the (mixed) hash of its key and `e` is its index plus one.
    *
    * The entry goes into the first empty slot from slot `h & mask`, i.e. the first empty slot
    * that [[probe]] reaches for the hash `h`.
    *
    * The key must not be in the table. No key is compared here, so a key that is added twice
    * gets two slots.
    *
    * The table must have an empty slot. Every caller keeps the table at most half full.
    *
    * Writes to `t`. A table is only written while it is built, before it becomes part of a map.
    */
  private def insert(t: Array[Int], h: Int, e: Int): Unit = {
    val mask = (t.length >> 1) - 1

    // Find the first empty slot. An empty slot has zero as its index plus one.
    var i = h & mask
    while (t((i << 1) + 1) != 0) {
      i = (i + 1) & mask
    }

    // Write the pair of the slot: the hash at `2 * i` and the index plus one at `2 * i + 1`.
    t(i << 1) = h
    t((i << 1) + 1) = e
  }

  /**
    * Returns a table of the given length with the entries of the table `t`.
    *
    * The hashes come from the table, so the keys are not touched.
    */
  private def rehash(t: Array[Int], length: Int): Array[Int] = {
    val res = new Array[Int](length)
    var s = 0
    while (s < t.length) {
      val e = t(s + 1)
      if (e != 0) insert(res, t(s), e)
      s += 2
    }
    res
  }

}

/**
  * An immutable map for the declarations of an AST root, e.g. from def symbols to defs.
  *
  * A compiler phase typically rewrites every declaration and keeps the symbols. The map is built
  * for that: its keys and its values are held apart, so [[parMapValues]] computes the new values
  * in parallel, straight into a new value array, and shares everything else with this map. No key
  * is hashed again and no work is left for the calling thread.
  *
  * == Representation ==
  *
  * The entries are stored densely, in insertion order, in the two parallel arrays `ks` and `vs`.
  *
  * The lookup table is an open-addressing hash table with linear probing. A slot is a pair of
  * integers: the hash of a key and the index of its entry plus one (zero marks an empty slot).
  * Storing the hash next to the index means that a probe touches a key only when the hashes match.
  *
  * The arrays are never written after construction, so maps share them freely: a map made by
  * [[parMapValues]] shares `ks` and `table` with its source and costs one array of values.
  *
  * Iteration is in insertion order.
  *
  * == Example ==
  *
  * The map `f -> d1, g -> d2, h -> d3`, where the keys hash to 13, 42 and 21. (The hashes are
  * made up to keep the example small.) Three entries get a table of eight slots, and a key with
  * the hash `x` starts its probe at slot `x & 7`.
  *
  * {{{
  *   index       0    1    2
  *             +----+----+----+
  *   ks        | f  | g  | h  |
  *             +----+----+----+
  *   vs        | d1 | d2 | d3 |
  *             +----+----+----+
  *
  *   slot        0    1    2    3    4    5    6    7
  *             +----+----+----+----+----+----+----+----+
  *   hash      |    |    | 42 |    |    | 13 | 21 |    |
  *             +----+----+----+----+----+----+----+----+
  *   index+1   | 0  | 0  | 2  | 0  | 0  | 1  | 3  | 0  |
  *             +----+----+----+----+----+----+----+----+
  * }}}
  *
  * Slot `s` is the pair `table(2 * s)` and `table(2 * s + 1)`. Both `f` and `h` start at slot 5.
  * `f` was added first, so `h` is in the next slot.
  *
  * A lookup of `h` starts at slot 5. The hash there is 13 and not 21, so the key `f` is not
  * read. Slot 6 has the hash 21 and the index 2: `ks(2)` equals `h` and the result is `vs(2)`.
  * A lookup of a key with the hash 10 starts at slot 2, passes it because 42 is not 10, and
  * stops at the empty slot 3: the key is absent.
  *
  * `m.parMapValues(f)` allocates the array `[ e1 | e2 | e3 ]` and nothing else:
  *
  * {{{
  *   m                                  m.parMapValues(f)
  *     ks    ----> [ f  | g  | h  ] <---- ks
  *     table ----> [ eight slots  ] <---- table
  *     vs    ----> [ d1 | d2 | d3 ]
  *                 [ e1 | e2 | e3 ] <---- vs
  * }}}
  */
final class DeclMap[K, +V] private(private val ks: Array[AnyRef], private val vs: Array[AnyRef], private val table: Array[Int]) {

  /**
    * Returns the number of entries.
    */
  def size: Int = ks.length

  /**
    * Returns `true` if the map has no entries.
    */
  def isEmpty: Boolean = ks.length == 0

  /**
    * Returns `true` if the map has an entry.
    */
  def nonEmpty: Boolean = ks.length != 0

  /**
    * Returns `true` if the map has an entry for the key `k`.
    */
  def contains(k: K): Boolean = indexOf(k) >= 0

  /**
    * Optionally returns the value of the key `k`.
    */
  def get(k: K): Option[V] = {
    val i = indexOf(k)
    if (i < 0) None else Some(vs(i).asInstanceOf[V])
  }

  /**
    * Returns the value of the key `k`. Throws if there is none.
    */
  def apply(k: K): V = {
    val i = indexOf(k)
    if (i < 0) throw new NoSuchElementException("key not found: " + k)
    vs(i).asInstanceOf[V]
  }

  /**
    * Returns the value of the key `k`, or `default` if there is none.
    */
  def getOrElse[V1 >: V](k: K, default: => V1): V1 = {
    val i = indexOf(k)
    if (i < 0) default else vs(i).asInstanceOf[V]
  }

  /**
    * Returns the keys, in insertion order.
    *
    * The result is an immutable view: it wraps the key array of this map and copies nothing.
    */
  def keys: Iterable[K] = ArraySeq.unsafeWrapArray(ks).asInstanceOf[Iterable[K]]

  /**
    * Returns the values, in insertion order.
    *
    * The result is an immutable view: it wraps the value array of this map and copies nothing.
    */
  def values: Iterable[V] = ArraySeq.unsafeWrapArray(vs).asInstanceOf[Iterable[V]]

  /**
    * Returns an iterator over the key-value pairs, in insertion order.
    */
  def iterator: Iterator[(K, V)] = new Iterator[(K, V)] {
    private var i = 0

    def hasNext: Boolean = i < ks.length

    def next(): (K, V) = {
      val kv = (ks(i).asInstanceOf[K], vs(i).asInstanceOf[V])
      i += 1
      kv
    }
  }

  /**
    * Returns the key-value pairs, in insertion order.
    */
  def toList: List[(K, V)] = iterator.toList

  /**
    * Returns a standard map with the same entries.
    */
  def toMap: Map[K, V] = iterator.toMap

  /**
    * Applies the function `f` to every value on the calling thread. The result has the same keys.
    *
    * The keys and the lookup table are shared with this map.
    */
  def mapValues[W](f: V => W): DeclMap[K, W] = {
    val in = vs
    val out = new Array[AnyRef](in.length)
    var i = 0
    while (i < in.length) {
      out(i) = f(in(i).asInstanceOf[V]).asInstanceOf[AnyRef]
      i += 1
    }
    new DeclMap(ks, out, table)
  }

  /**
    * Applies the function `f` to every value in parallel. The result has the same keys.
    *
    * The keys and the lookup table are shared with this map.
    */
  def parMapValues[W](f: V => W)(implicit flix: Flix): DeclMap[K, W] = {
    val in = vs
    val out = new Array[AnyRef](in.length)
    ParOps.parForeach(in.length)(i => out(i) = f(in(i).asInstanceOf[V]).asInstanceOf[AnyRef])
    new DeclMap(ks, out, table)
  }

  /**
    * Applies the function `f` to every value in parallel. The result has the same keys.
    *
    * The values are scheduled in ascending `priorityOf` order, i.e. the value with the smallest
    * priority is started first. Pass e.g. negated sizes to start work early on the biggest values.
    */
  def parMapValuesWithPriority[W](priorityOf: V => Int)(f: V => W)(implicit flix: Flix): DeclMap[K, W] = {
    val in = vs
    val n = in.length

    // Sort the indices by priority. An index breaks ties, so the schedule is deterministic.
    val order = new Array[Long](n)
    var i = 0
    while (i < n) {
      order(i) = (priorityOf(in(i).asInstanceOf[V]).toLong << 32) | i.toLong
      i += 1
    }
    java.util.Arrays.sort(order)

    val out = new Array[AnyRef](n)
    ParOps.parForeach(n) { j =>
      val idx = order(j).toInt
      out(idx) = f(in(idx).asInstanceOf[V]).asInstanceOf[AnyRef]
    }
    new DeclMap(ks, out, table)
  }

  /**
    * Returns the map with the entries that satisfy the predicate `p`, in the same order.
    */
  def filter(p: (K, V) => Boolean): DeclMap[K, V] = {
    val n = ks.length

    // `remap(i)` is the new index of entry `i` plus one, or zero if the entry is dropped.
    val remap = new Array[Int](n)
    var c = 0
    var i = 0
    while (i < n) {
      if (p(ks(i).asInstanceOf[K], vs(i).asInstanceOf[V])) {
        c += 1
        remap(i) = c
      }
      i += 1
    }
    if (c == n) return this
    if (c == 0) return DeclMap.empty

    val newKs = new Array[AnyRef](c)
    val newVs = new Array[AnyRef](c)
    i = 0
    while (i < n) {
      val r = remap(i)
      if (r != 0) {
        newKs(r - 1) = ks(i)
        newVs(r - 1) = vs(i)
      }
      i += 1
    }

    // Build the new table from the hashes in the old table, so that no key is hashed again.
    val newTable = new Array[Int](2 * DeclMap.slots(c))
    var s = 0
    while (s < table.length) {
      val e = table(s + 1)
      if (e != 0) {
        val r = remap(e - 1)
        if (r != 0) DeclMap.insert(newTable, table(s), r)
      }
      s += 2
    }
    new DeclMap(newKs, newVs, newTable)
  }

  /**
    * Returns this map extended with the entries of `that` map.
    *
    * A key in both maps gets the value from `that` map and keeps its position in this map. The
    * new keys follow, in the order of `that` map.
    */
  def ++[V1 >: V](that: DeclMap[K, V1]): DeclMap[K, V1] = {
    if (that.isEmpty) return this
    if (this.isEmpty) return that

    val n1 = ks.length
    val n2 = that.ks.length

    // The hashes of the entries of `that` map, recovered from its table.
    val hs2 = new Array[Int](n2)
    var s = 0
    while (s < that.table.length) {
      val e = that.table(s + 1)
      if (e != 0) hs2(e - 1) = that.table(s)
      s += 2
    }

    var newKs = java.util.Arrays.copyOf(ks, n1 + n2)
    var newVs = java.util.Arrays.copyOf(vs, n1 + n2)
    val fresh = new Array[Int](n2) // The hashes of the appended entries.
    var c = n1
    var j = 0
    while (j < n2) {
      val k = that.ks(j)
      val i = DeclMap.probe(ks, table, k, hs2(j))
      if (i >= 0) {
        newVs(i) = that.vs(j)
      } else {
        newKs(c) = k
        newVs(c) = that.vs(j)
        fresh(c - n1) = hs2(j)
        c += 1
      }
      j += 1
    }
    if (c == n1) {
      // No key is new: only the values differ, so the keys and the table are shared.
      return new DeclMap(ks, java.util.Arrays.copyOf(newVs, n1), table)
    }
    if (c < n1 + n2) {
      newKs = java.util.Arrays.copyOf(newKs, c)
      newVs = java.util.Arrays.copyOf(newVs, c)
    }

    val length = 2 * DeclMap.slots(c)
    val newTable = if (length == table.length) table.clone() else DeclMap.rehash(table, length)
    var i = n1
    while (i < c) {
      DeclMap.insert(newTable, fresh(i - n1), i + 1)
      i += 1
    }
    new DeclMap(newKs, newVs, newTable)
  }

  /**
    * Returns this map extended with the given key-value pairs. See the other overload.
    */
  def ++[V1 >: V](kvs: IterableOnce[(K, V1)]): DeclMap[K, V1] = this ++ DeclMap.from(kvs)

  /**
    * Returns this map extended with the given key-value pair.
    *
    * Copies the map. Use [[++]] to add many entries.
    */
  def +[V1 >: V](kv: (K, V1)): DeclMap[K, V1] = this ++ DeclMap.from(kv :: Nil)

  /**
    * Returns a string representation of the map.
    */
  override def toString: String = iterator.map(kv => kv._1.toString + " -> " + kv._2).mkString("DeclMap(", ", ", ")")

  /**
    * Returns the index of the entry of the key `k`, or `-1` if there is none.
    */
  private def indexOf(k: K): Int = {
    val key = k.asInstanceOf[AnyRef]
    DeclMap.probe(ks, table, key, DeclMap.mix(key.hashCode()))
  }

}
