/*
 * Copyright 2025 Magnus Madsen
 *
 * Use of this source code is governed by the Apache 2.0 license
 * that can be found in the LICENSE.md file.
 */

///
/// Type of mutable hash maps that preserve insertion order, and its functions.
///
pub mod MutHashMap {

    ///
    /// Type of mutable hash maps that preserve insertion order.
    ///
    /// Uses a hash table with separate chaining for collisions and a doubly-linked list
    /// to maintain insertion order.
    ///
    pub struct MutHashMap[k: Type, v: Type, r: Region] {
        rc:          Region[r],
        mut buckets: Array[Option[Node[k, v, r]], r], // Hash table buckets
        mut head:    Option[Node[k, v, r]], // First entry in insertion order
        mut tail:    Option[Node[k, v, r]], // Last entry in insertion order
        mut size:    Int32 // Number of entries
    }

    instance Iterable[MutHashMap[k, v, r1]] {
        type Elm = (k, v)
        type Aef = Read[r1]
        pub def iterator(rc: Region[r2], m: MutHashMap[k, v, r1]): Iterator[(k, v), { Read[r1], Read[r2], Write[r2] }, r2] \ { Read[r1], Write[r2] } =
            MutHashMap.iterator(rc, m)
    }

    instance ForEach[MutHashMap[k, v, r]] {
        type Elm = (k, v)
        type Aef = Read[r]
        pub def forEach(f: ((k, v)) -> Unit \ ef, m: MutHashMap[k, v, r]): Unit \ { ef, Read[r] } =
            MutHashMap.forEach((k, v) -> f((k, v)), m)
    }

    instance Indexable[MutHashMap[k, v, r]] with Eq[k], Hash[k] {
        type Elm = v
        type Idx = k
        type Aef = { Read[r], KeyNotFound }

        pub def get(t: MutHashMap[k, v, r], i: k): v \ { Read[r], KeyNotFound } = {
            match MutHashMap.get(i, t) {
                case Some(v) => v
                case None    => KeyNotFound.keyNotFound("key not found")
            }
        }
    }

    instance IndexableMut[MutHashMap[k, v, r]] with Eq[k], Hash[k] {
        type Aef = { Read[r], Write[r] }

        pub def put(t: MutHashMap[k, v, r], i: k, v: v): Unit \ { Read[r], Write[r] } = MutHashMap.put(i, v, t)
    }

    instance Formattable[MutHashMap[k, v, r]] with Formattable[k], Formattable[v] {
        type Aef = { Formattable.Aef[k], Formattable.Aef[v], Read[r] }

        pub def format(x: MutHashMap[k, v, r]): RichString \ { Formattable.Aef[k], Formattable.Aef[v], Read[r] } =
            use RichString.{fromString, joinWith};
            let kvs = MutHashMap.toList(x) |> List.map(match (k, v) -> Formattable.format(k) + fromString(" => ") + Formattable.format(v));
            fromString("MutHashMap#{") + joinWith(identity, fromString(", "), kvs) + fromString("}")
    }

    ///
    /// Constant denoting the minimum allowed capacity of the bucket array.
    ///
    def minCapacity(): Int32 = 8

    ///
    /// Constant denoting the smallest valid load factor.
    ///
    def minLoadFactor(): Float32 = 0.25f32

    ///
    /// Constant denoting the largest valid load factor.
    ///
    def maxLoadFactor(): Float32 = 0.75f32

    ///
    /// Represents an internal entry node for the hash map.
    ///
    /// Each entry is part of both a hash bucket chain and the insertion order chain.
    ///
    struct Node[k: Type, v: Type, r: Region] {
        key:            k, // The key for this entry
        hash:           Int32, // Cached hash code for the key
        mut value:      v, // The value associated with the key
        mut bucketNext: Option[Node[k, v, r]], // Next entry in the same bucket
        mut orderPrev:  Option[Node[k, v, r]], // Previous entry in insertion order
        mut orderNext:  Option[Node[k, v, r]] // Next entry in insertion order
    }

    /// Functions on the entry nodes of the hash map.
    mod Node {
        /// Returns the key of the entry `e`.
        pub def getKey(e: Node[k, v, r]): k = e->key

        /// Returns the value of the entry `e`.
        pub def getValue(e: Node[k, v, r]): v \ Read[r] = e->value

        /// Sets the value of the entry `e` to `v`.
        pub def setValue(v: v, e: Node[k, v, r]): Unit \ Write[r] = e->value = v

        /// Returns the cached hash code of the key of the entry `e`.
        pub def getHash(e: Node[k, v, r]): Int32 = e->hash

        /// Returns the next entry in the same bucket as `e`, if any.
        pub def getBucketNext(e: Node[k, v, r]): Option[Node[k, v, r]] \ Read[r] = e->bucketNext

        /// Sets the next entry in the same bucket as `e` to `next`.
        pub def setBucketNext(next: Option[Node[k, v, r]], e: Node[k, v, r]): Unit \ Write[r] = e->bucketNext = next

        /// Returns the entry preceding `e` in insertion order, if any.
        pub def getOrderPrev(e: Node[k, v, r]): Option[Node[k, v, r]] \ Read[r] = e->orderPrev

        /// Sets the entry preceding `e` in insertion order to `prev`.
        pub def setOrderPrev(prev: Option[Node[k, v, r]], e: Node[k, v, r]): Unit \ Write[r] = e->orderPrev = prev

        /// Returns the entry following `e` in insertion order, if any.
        pub def getOrderNext(e: Node[k, v, r]): Option[Node[k, v, r]] \ Read[r] = e->orderNext

        /// Sets the entry following `e` in insertion order to `next`.
        pub def setOrderNext(next: Option[Node[k, v, r]], e: Node[k, v, r]): Unit \ Write[r] = e->orderNext = next
    }

    ///
    /// Returns `true` if `m` is empty.
    ///
    pub def isEmpty(m: MutHashMap[k, v, r]): Bool \ Read[r] =
        m->size == 0

    ///
    /// Returns `true` if `m` is non-empty.
    ///
    pub def nonEmpty(m: MutHashMap[k, v, r]): Bool \ Read[r] =
        not isEmpty(m)

    ///
    /// Returns the number of entries in `m`.
    ///
    pub def size(m: MutHashMap[k, v, r]): Int32 \ Read[r] =
        m->size

    ///
    /// Returns an empty MutHashMap.
    ///
    pub def empty(rc: Region[r]): MutHashMap[k, v, r] \ Write[r] =
        emptyWithCapacity(rc, minCapacity())

    ///
    /// Returns an empty mutable hash map with the given capacity.
    ///
    /// The capacity is rounded up to the minimum capacity.
    ///
    pub def emptyWithCapacity(rc: Region[r], capacity: Int32): MutHashMap[k, v, r] \ Write[r] =
        let cap = Int32.max(capacity, minCapacity());
        let buckets = Array.repeat(rc, cap, None);
        new MutHashMap @ rc {rc = rc, buckets = buckets, head = None, tail = None, size = 0}

    ///
    /// Returns a mutable hash map with a single key-value pair `k => v`.
    ///
    pub def singleton(rc: Region[r], k: k, v: v): MutHashMap[k, v, r] \ { Read[r], Write[r] } with Eq[k], Hash[k] =
        let m = empty(rc);
        put(k, v, m);
        m

    ///
    /// Returns the set of all keys in `m`.
    ///
    pub def keysOf(m: MutHashMap[k, v, r]): Set[k] \ Read[r] with Order[k] =
        foldLeftWithKey((acc, k, _) -> Set.insert(k, acc), Set.empty(), m)

    ///
    /// Returns a list of all values in `m` in insertion order.
    ///
    pub def valuesOf(m: MutHashMap[k, v, r]): List[v] \ Read[r] =
        foldRight((v, acc) -> v :: acc, Nil, m)

    ///
    /// Returns `Some(v)` if key `k` exists in `m`, otherwise `None`.
    ///
    pub def get(k: k, m: MutHashMap[k, v, r]): Option[v] \ Read[r] with Eq[k], Hash[k] =
        let hash = Hash.hash(k);
        let idx = indexOfBucket(hash, Array.length(m->buckets));
        match findInBucket(k, Array.get(idx, m->buckets)) {
            case None        => None
            case Some(entry) => Some(Node.getValue(entry))
        }

    ///
    /// Returns the value associated with key `k` in `m`.
    ///
    /// If `k` does not exist, inserts `k` with value `default` and returns `default`.
    ///
    pub def getOrElsePut(k: k, default: v, m: MutHashMap[k, v, r]): v \ { Read[r], Write[r] } with Eq[k], Hash[k] =
        match get(k, m) {
            case Some(v) => v
            case None =>
                put(k, default, m);
                default
        }

    ///
    /// Returns the value associated with key `k`, or `default` if not found.
    ///
    pub def getWithDefault(k: k, default: v, m: MutHashMap[k, v, r]): v \ Read[r] with Eq[k], Hash[k] =
        Option.getWithDefault(default, get(k, m))

    ///
    /// Returns the value associated with key `k` in the mutable hash map `m`.
    ///
    /// Aborts if the key is not present.
    ///
    pub def getOrAbort(k: k, m: MutHashMap[k, v, r]): v \ { Read[r], Abort } with Eq[k], Hash[k] =
        match MutHashMap.get(k, m) {
            case None    => Abort.abortWithTrace("MutHashMap.getOrAbort(): key not found")
            case Some(v) => v
        }

    ///
    /// Converts hash code to a valid bucket index.
    ///
    def indexOfBucket(hash: Int32, numBuckets: Int32): Int32 =
        // Note: Modulo ensures that the result cannot be negative.
        // So there is no risk that we index into the array with a negative index.
        Int32.modulo(hash, numBuckets)

    ///
    /// Searches for an entry with the given key in the bucket chain.
    ///
    def findInBucket(k: k, bucket: Option[Node[k, v, r]]): Option[Node[k, v, r]] \ Read[r] with Eq[k] =
        match bucket {
            case None => None
            case Some(entry) =>
                if (k == Node.getKey(entry))
                    Some(entry)
                else
                    findInBucket(k, Node.getBucketNext(entry))
        }

    ///
    /// Returns `true` if key `k` exists in `m`.
    ///
    pub def memberOf(k: k, m: MutHashMap[k, v, r]): Bool \ Read[r] with Eq[k], Hash[k] =
        let hash = Hash.hash(k);
        let idx = indexOfBucket(hash, Array.length(m->buckets));
        match findInBucket(k, Array.get(idx, m->buckets)) {
            case None    => false
            case Some(_) => true
        }

    ///
    /// Returns the first key-value pair that was inserted into the mutable map `m`.
    ///
    /// Returns `None` if the map is empty.
    ///
    pub def first(m: MutHashMap[k, v, r]): Option[(k, v)] \ Read[r] =
        match m->head {
            case None        => None
            case Some(entry) => Some((Node.getKey(entry), Node.getValue(entry)))
        }

    ///
    /// Returns the last key-value pair that was inserted into the mutable map `m`.
    ///
    /// Returns `None` if the map is empty.
    ///
    pub def last(m: MutHashMap[k, v, r]): Option[(k, v)] \ Read[r] =
        match m->tail {
            case None        => None
            case Some(entry) => Some((Node.getKey(entry), Node.getValue(entry)))
        }

    ///
    /// Returns the first key that was inserted into the mutable map `m`.
    ///
    /// Returns `None` if the map is empty.
    ///
    pub def firstKey(m: MutHashMap[k, v, r]): Option[k] \ Read[r] =
        first(m) |> Option.map(fst)

    ///
    /// Returns the last key that was inserted into the mutable map `m`.
    ///
    /// Returns `None` if the map is empty.
    ///
    pub def lastKey(m: MutHashMap[k, v, r]): Option[k] \ Read[r] =
        last(m) |> Option.map(fst)

    ///
    /// Returns the first value that was inserted into the mutable map `m`.
    ///
    /// Returns `None` if the map is empty.
    ///
    pub def firstValue(m: MutHashMap[k, v, r]): Option[v] \ Read[r] =
        first(m) |> Option.map(snd)

    ///
    /// Returns the last value that was inserted into the mutable map `m`.
    ///
    /// Returns `None` if the map is empty.
    ///
    pub def lastValue(m: MutHashMap[k, v, r]): Option[v] \ Read[r] =
        last(m) |> Option.map(snd)

    ///
    /// Inserts key `k` with value `v` into `m`.
    ///
    /// If the key already exists, updates its value (does not change insertion order).
    ///
    pub def put(k: k, v: v, m: MutHashMap[k, v, r]): Unit \ { Read[r], Write[r] } with Eq[k], Hash[k] =
        putWithKey((_, newV, _) -> newV, k, v, m)

    ///
    /// Adds all key-value pairs in the collection `kvs` to the mutable map `m`.
    ///
    pub def putAll(kvs: t, m: MutHashMap[k, v, r]): Unit \ { ForEach.Aef[t], Read[r], Write[r] } with Eq[k], Hash[k], ForEach[t] where ForEach.Elm[t] ~ (k, v) =
        foreach ((k, v) <- kvs) {
            put(k, v, m)
        }

    ///
    /// Inserts key `k` with value `v` into `m`, using combiner function `f` if key exists.
    ///
    /// If key exists with value `oldV`, updates to `f(v, oldV)`.
    ///
    /// Otherwise, inserts `k => v`.
    ///
    pub def putWith(f: (v, v) -> v \ ef, k: k, v: v, m: MutHashMap[k, v, r]): Unit \ { ef, Read[r], Write[r] } with Eq[k], Hash[k] =
        putWithKey((_, newV, oldV) -> f(newV, oldV), k, v, m)

    ///
    /// Inserts key `k` with value `v` into `m`, using combiner function `f` with key if key exists.
    ///
    /// If key exists with value `oldV`, updates to `f(k, v, oldV)`.
    ///
    /// Otherwise, inserts `k => v`.
    ///
    pub def putWithKey(f: (k, v, v) -> v \ ef, k: k, v: v, m: MutHashMap[k, v, r]): Unit \ { ef, Read[r], Write[r] } with Eq[k], Hash[k] =
        let hash = Hash.hash(k);
        let numBuckets = Array.length(m->buckets);
        let idx = indexOfBucket(hash, numBuckets);
        let bucket = Array.get(idx, m->buckets);

        match findInBucket(k, bucket) {
            case Some(entry) =>
                // Key exists, combine values with key
                Node.setValue(f(k, v, Node.getValue(entry)), entry)
            case None =>
                // Key doesn't exist, insert normally
                let entry = new Node @ m->rc {
                    key = k,
                    value = v,
                    hash = hash,
                    bucketNext = bucket,
                    orderPrev = m->tail,
                    orderNext = None
                };
                Array.put(Some(entry), idx, m->buckets);
                match m->tail {
                    case None =>
                        m->head = Some(entry);
                        m->tail = Some(entry)
                    case Some(tailEntry) =>
                        Node.setOrderNext(Some(entry), tailEntry);
                        m->tail = Some(entry)
                };
                m->size = m->size + 1;
                expand(m)
        }

    ///
    /// Updates the value at key `k` using function `f` if the key exists.
    ///
    /// Does nothing if the key does not exist.
    ///
    pub def adjust(f: v -> v \ ef, k: k, m: MutHashMap[k, v, r]): Unit \ { ef, Read[r], Write[r] } with Eq[k], Hash[k] =
        adjustWithKey((_, v) -> f(v), k, m)

    ///
    /// Updates the value at key `k` using function `f` with key if the key exists.
    ///
    /// Does nothing if the key does not exist.
    ///
    pub def adjustWithKey(f: (k, v) -> v \ ef, k: k, m: MutHashMap[k, v, r]): Unit \ { ef, Read[r], Write[r] } with Eq[k], Hash[k] =
        let hash = Hash.hash(k);
        let idx = indexOfBucket(hash, Array.length(m->buckets));
        match findInBucket(k, Array.get(idx, m->buckets)) {
            case Some(entry) => Node.setValue(f(k, Node.getValue(entry)), entry)
            case None        => ()
        }

    ///
    /// Updates or removes the value at key `k` based on function `f`.
    ///
    /// If key exists and `f(oldValue) = Some(newValue)`, updates to newValue.
    ///
    /// If key exists and `f(oldValue) = None`, removes the entry.
    ///
    /// Does nothing if the key does not exist.
    ///
    pub def update(f: v -> Option[v] \ ef, k: k, m: MutHashMap[k, v, r]): Unit \ { ef, Read[r], Write[r] } with Eq[k], Hash[k] =
        updateWithKey((_, v) -> f(v), k, m)

    ///
    /// Updates or removes the value at key `k` based on function `f` with key.
    ///
    /// If key exists and `f(k, oldValue) = Some(newValue)`, updates to newValue.
    ///
    /// If key exists and `f(k, oldValue) = None`, removes the entry.
    ///
    /// Does nothing if the key does not exist.
    ///
    pub def updateWithKey(f: (k, v) -> Option[v] \ ef, k: k, m: MutHashMap[k, v, r]): Unit \ { ef, Read[r], Write[r] } with Eq[k], Hash[k] =
        let hash = Hash.hash(k);
        let idx = indexOfBucket(hash, Array.length(m->buckets));
        match findInBucket(k, Array.get(idx, m->buckets)) {
            case Some(entry) =>
                match f(k, Node.getValue(entry)) {
                    case Some(newValue) => Node.setValue(newValue, entry)
                    case None           => remove(k, m)
                }
            case None => ()
        }

    ///
    /// Removes key `k` from `m`.
    ///
    pub def remove(k: k, m: MutHashMap[k, v, r]): Unit \ { Read[r], Write[r] } with Eq[k], Hash[k] =
        // Removal is a two-phase process:
        // 1. Remove the entry from its bucket chain (hash table structure)
        // 2. Remove the entry from the insertion order chain (doubly-linked list)

        // Phase 1: Find and remove from bucket chain
        let hash = Hash.hash(k);
        let numBuckets = Array.length(m->buckets);
        let idx = indexOfBucket(hash, numBuckets);
        let bucket = Array.get(idx, m->buckets);

        // Helper to traverse bucket chain and remove matching entry
        // Returns Some(entry) if found and removed, None otherwise
        def removeFromBucket(curr, prev) = match curr {
            case None => None
            case Some(entry) =>
                if (k == Node.getKey(entry)) {
                    // Found the entry - remove it from bucket chain
                    match prev {
                        case None =>
                            // Node is first in bucket - update bucket head
                            Array.put(Node.getBucketNext(entry), idx, m->buckets)
                        case Some(prevEntry) =>
                            // Node is in middle/end - bypass it in the chain
                            Node.setBucketNext(Node.getBucketNext(entry), prevEntry)
                    };
                    Some(entry)
                } else {
                    // Keep searching
                    removeFromBucket(Node.getBucketNext(entry), Some(entry))
                }
        };

        // Phase 2: If entry was found, also remove from insertion order chain
        match removeFromBucket(bucket, None) {
            case None => () // Key not found, nothing to do
            case Some(entry) =>
                // Update the previous entry's next pointer (or map head if no previous)
                match Node.getOrderPrev(entry) {
                    case None =>
                        // Removing the head of insertion order
                        m->head = Node.getOrderNext(entry)
                    case Some(prevEntry) =>
                        // Bypass this entry in the order chain
                        Node.setOrderNext(Node.getOrderNext(entry), prevEntry)
                };

                // Update the next entry's previous pointer (or map tail if no next)
                match Node.getOrderNext(entry) {
                    case None =>
                        // Removing the tail of insertion order
                        m->tail = Node.getOrderPrev(entry)
                    case Some(nextEntry) =>
                        // Bypass this entry in the order chain
                        Node.setOrderPrev(Node.getOrderPrev(entry), nextEntry)
                };

                // Update size and potentially shrink the bucket array
                m->size = m->size - 1;
                shrink(m)
        }

    ///
    /// Removes all entries from `m`.
    ///
    pub def clear(m: MutHashMap[k, v, r]): Unit \ { Read[r], Write[r] } =
        let numBuckets = Array.length(m->buckets);
        Array.updateSequence(0, Array.repeat(m->rc, numBuckets, None), m->buckets);
        m->head = None;
        m->tail = None;
        m->size = 0

    ///
    /// Returns the load factor of `m`.
    ///
    def loadFactor(m: MutHashMap[k, v, r]): Float32 \ Read[r] =
        Int32.toFloat32(m->size) / Int32.toFloat32(Array.length(m->buckets))

    ///
    /// Doubles the bucket array size if load factor >= maxLoadFactor.
    ///
    def expand(m: MutHashMap[k, v, r]): Unit \ { Read[r], Write[r] } =
        if (loadFactor(m) >= maxLoadFactor())
            resize(m, Array.length(m->buckets) * 2)
        else
            ()

    ///
    /// Halves the bucket array size if load factor <= minLoadFactor.
    ///
    def shrink(m: MutHashMap[k, v, r]): Unit \ { Read[r], Write[r] } =
        let currentCapacity = Array.length(m->buckets);
        let newCapacity = currentCapacity / 2;
        if (loadFactor(m) <= minLoadFactor() and newCapacity >= minCapacity())
            resize(m, newCapacity)
        else
            ()

    ///
    /// Resizes the bucket array to `newCapacity` and rehashes all entries.
    ///
    def resize(m: MutHashMap[k, v, r], newCapacity: Int32): Unit \ { Read[r], Write[r] } =
        // Create new bucket array
        let newBuckets = Array.repeat(m->rc, newCapacity, None);

        // Rehash all entries by walking the order chain
        def rehashEntry(curr) = match curr {
            case None => ()
            case Some(entry) =>
                // Compute new bucket index
                let idx = indexOfBucket(Node.getHash(entry), newCapacity);
                let bucket = Array.get(idx, newBuckets);

                // Insert into new bucket chain
                Node.setBucketNext(bucket, entry);
                Array.put(Some(entry), idx, newBuckets);

                // Continue with next entry in order chain
                rehashEntry(Node.getOrderNext(entry))
        };

        rehashEntry(m->head);
        m->buckets = newBuckets

    ///
    /// Applies `f` to each key-value pair in `m` in insertion order.
    ///
    pub def forEach(f: (k, v) -> Unit \ ef, m: MutHashMap[k, v, r]): Unit \ { ef, Read[r] } =
        def loop(curr) = match curr {
            case None => ()
            case Some(entry) =>
                f(Node.getKey(entry), Node.getValue(entry));
                loop(Node.getOrderNext(entry))
        };
        loop(m->head)

    ///
    /// Applies `f` to each key-value pair in `m` along with its index in insertion order.
    ///
    pub def forEachWithIndex(f: (Int32, k, v) -> Unit \ ef, m: MutHashMap[k, v, r]): Unit \ { ef, Read[r] } = region rc {
        let ix = Ref.fresh(rc, 0);
        forEach(
            (k, v) -> {
                let i = Ref.get(ix);
                f(i, k, v);
                Ref.put(i + 1, ix)
            },
            m
        )
    }

    ///
    /// Returns an iterator over key-value pairs in `m` in insertion order.
    ///
    pub def iterator(rc: Region[r2], m: MutHashMap[k, v, r1]): Iterator[(k, v), { Read[r1], Read[r2], Write[r2] }, r2] \ { Read[r1], Write[r2] } =
        let curr = Ref.fresh(rc, m->head);
        def next() = match Ref.get(curr) {
            case None => None
            case Some(entry) =>
                Ref.put(Node.getOrderNext(entry), curr);
                Some((Node.getKey(entry), Node.getValue(entry)))
        };
        Iterator.unfoldWithIter(rc, next)

    ///
    /// Returns an iterator over keys in `m` in insertion order.
    ///
    pub def iteratorKeys(rc: Region[r2], m: MutHashMap[k, v, r1]): Iterator[k, { Read[r1], Read[r2], Write[r2] }, r2] \ { Read[r1], Write[r2] } =
        iterator(rc, m) |> Iterator.map(fst)

    ///
    /// Returns an iterator over values in `m` in insertion order.
    ///
    pub def iteratorValues(rc: Region[r2], m: MutHashMap[k, v, r1]): Iterator[v, { Read[r1], Read[r2], Write[r2] }, r2] \ { Read[r1], Write[r2] } =
        iterator(rc, m) |> Iterator.map(snd)

    ///
    /// Returns a new mutable hash map with values transformed by function `f`.
    ///
    /// Keys and insertion order are preserved.
    ///
    pub def map(rc: Region[r2], f: v1 -> v2 \ ef, m: MutHashMap[k, v1, r1]): MutHashMap[k, v2, r2] \ { ef, Read[r1], Read[r2], Write[r2] } with Eq[k], Hash[k] =
        let result = emptyWithCapacity(rc, size(m));
        forEach((k, v) -> put(k, f(v), result), m);
        result

    ///
    /// Returns a new mutable hash map with values transformed by function `f` with access to keys.
    ///
    /// Keys and insertion order are preserved.
    ///
    pub def mapWithKey(rc: Region[r2], f: (k, v1) -> v2 \ ef, m: MutHashMap[k, v1, r1]): MutHashMap[k, v2, r2] \ { ef, Read[r1], Read[r2], Write[r2] } with Eq[k], Hash[k] =
        let result = emptyWithCapacity(rc, size(m));
        forEach((k, v) -> put(k, f(k, v), result), m);
        result

    ///
    /// Transforms all values in `m` in-place using function `f`.
    ///
    pub def transform(f: v -> v \ ef, m: MutHashMap[k, v, r]): Unit \ { ef, Read[r], Write[r] } =
        transformWithKey((_, v) -> f(v), m)

    ///
    /// Transforms all values in `m` in-place using function `f` with access to keys.
    ///
    pub def transformWithKey(f: (k, v) -> v \ ef, m: MutHashMap[k, v, r]): Unit \ { ef, Read[r], Write[r] } =
        def loop(curr) = match curr {
            case None => ()
            case Some(entry) =>
                Node.setValue(f(Node.getKey(entry), Node.getValue(entry)), entry);
                loop(Node.getOrderNext(entry))
        };
        loop(m->head)

    ///
    /// Removes all entries from `m` where `f(value)` returns false.
    ///
    pub def refine(f: v -> Bool \ ef, m: MutHashMap[k, v, r]): Unit \ { ef, Read[r], Write[r] } with Eq[k], Hash[k] =
        refineWithKey((_, v) -> f(v), m)

    ///
    /// Removes all entries from `m` where `f(key, value)` returns false.
    ///
    pub def refineWithKey(f: (k, v) -> Bool \ ef, m: MutHashMap[k, v, r]): Unit \ { ef, Read[r], Write[r] } with Eq[k], Hash[k] =
        // Two-pass: collect keys to remove, then remove them
        def collectKeys(curr, acc) = match curr {
            case None => acc
            case Some(entry) =>
                let k = Node.getKey(entry);
                let v = Node.getValue(entry);
                let newAcc = if (f(k, v)) acc else k :: acc;
                collectKeys(Node.getOrderNext(entry), newAcc)
        };
        let keysToRemove = collectKeys(m->head, Nil);
        List.forEach(k -> remove(k, m), keysToRemove)

    ///
    /// Applies `f` to a start value `s` and all values in `m` going from left to right (insertion order).
    ///
    pub def foldLeft(f: (b, v) -> b \ ef, s: b, m: MutHashMap[k, v, r]): b \ { ef, Read[r] } =
        def loop(curr, acc) = match curr {
            case None => acc
            case Some(entry) =>
                loop(Node.getOrderNext(entry), f(acc, Node.getValue(entry)))
        };
        loop(m->head, s)

    ///
    /// Applies `f` to a start value `s` and all key-value pairs in `m` going from left to right (insertion order).
    ///
    pub def foldLeftWithKey(f: (b, k, v) -> b \ ef, s: b, m: MutHashMap[k, v, r]): b \ { ef, Read[r] } =
        def loop(curr, acc) = match curr {
            case None => acc
            case Some(entry) =>
                loop(Node.getOrderNext(entry), f(acc, Node.getKey(entry), Node.getValue(entry)))
        };
        loop(m->head, s)

    ///
    /// Applies `f` to a start value `s` and all values in `m` going from right to left (reverse insertion order).
    ///
    pub def foldRight(f: (v, b) -> b \ ef, s: b, m: MutHashMap[k, v, r]): b \ { ef, Read[r] } =
        def loop(curr, acc) = match curr {
            case None => acc
            case Some(entry) =>
                loop(Node.getOrderPrev(entry), f(Node.getValue(entry), acc))
        };
        loop(m->tail, s)

    ///
    /// Applies `f` to a start value `s` and all key-value pairs in `m` going from right to left (reverse insertion order).
    ///
    pub def foldRightWithKey(f: (k, v, b) -> b \ ef, s: b, m: MutHashMap[k, v, r]): b \ { ef, Read[r] } =
        def loop(curr, acc) = match curr {
            case None => acc
            case Some(entry) =>
                loop(Node.getOrderPrev(entry), f(Node.getKey(entry), Node.getValue(entry), acc))
        };
        loop(m->tail, s)

    ///
    /// Returns the result of mapping each value and combining the results using a monoid.
    ///
    pub def foldMap(f: v -> b \ ef, m: MutHashMap[k, v, r]): b \ { ef, Read[r] } with Monoid[b] =
        foldLeft((acc, x) -> Monoid.combine(acc, f(x)), Monoid.empty(), m)

    ///
    /// Returns `true` if at least one key-value pair in `m` satisfies the predicate `f`.
    ///
    pub def exists(f: (k, v) -> Bool \ ef, m: MutHashMap[k, v, r]): Bool \ { ef, Read[r] } =
        def loop(curr) = match curr {
            case None => false
            case Some(entry) =>
                if (f(Node.getKey(entry), Node.getValue(entry)))
                    true
                else
                    loop(Node.getOrderNext(entry))
        };
        loop(m->head)

    ///
    /// Returns `true` if all key-value pairs in `m` satisfy the predicate `f`.
    ///
    pub def forAll(f: (k, v) -> Bool \ ef, m: MutHashMap[k, v, r]): Bool \ { ef, Read[r] } =
        def loop(curr) = match curr {
            case None => true
            case Some(entry) =>
                if (f(Node.getKey(entry), Node.getValue(entry)))
                    loop(Node.getOrderNext(entry))
                else
                    false
        };
        loop(m->head)

    ///
    /// Returns the number of key-value pairs in `m` that satisfy the predicate `f`.
    ///
    pub def count(f: (k, v) -> Bool \ ef, m: MutHashMap[k, v, r]): Int32 \ { ef, Read[r] } =
        def loop(curr, acc) = match curr {
            case None => acc
            case Some(entry) =>
                let newAcc = if (f(Node.getKey(entry), Node.getValue(entry))) acc + 1 else acc;
                loop(Node.getOrderNext(entry), newAcc)
        };
        loop(m->head, 0)

    ///
    /// Returns the first key-value pair in `m` (in insertion order) that satisfies the predicate `f`.
    ///
    /// Alias for `findLeft`.
    ///
    pub def find(f: (k, v) -> Bool \ ef, m: MutHashMap[k, v, r]): Option[(k, v)] \ { ef, Read[r] } =
        findLeft(f, m)

    ///
    /// Returns the first key-value pair in `m` (from left, in insertion order) that satisfies the predicate `f`.
    ///
    pub def findLeft(f: (k, v) -> Bool \ ef, m: MutHashMap[k, v, r]): Option[(k, v)] \ { ef, Read[r] } =
        def loop(curr) = match curr {
            case None => None
            case Some(entry) =>
                let k = Node.getKey(entry);
                let v = Node.getValue(entry);
                if (f(k, v))
                    Some((k, v))
                else
                    loop(Node.getOrderNext(entry))
        };
        loop(m->head)

    ///
    /// Returns the first key-value pair in `m` (from right, in reverse insertion order) that satisfies the predicate `f`.
    ///
    pub def findRight(f: (k, v) -> Bool \ ef, m: MutHashMap[k, v, r]): Option[(k, v)] \ { ef, Read[r] } =
        def loop(curr) = match curr {
            case None => None
            case Some(entry) =>
                let k = Node.getKey(entry);
                let v = Node.getValue(entry);
                if (f(k, v))
                    Some((k, v))
                else
                    loop(Node.getOrderPrev(entry))
        };
        loop(m->tail)

    ///
    /// Returns a shallow copy of `m` in region `rc2`.
    ///
    /// All key-value pairs are copied in insertion order.
    ///
    pub def copy(rc: Region[r2], m: MutHashMap[k, v, r1]): MutHashMap[k, v, r2] \ { Read[r1], Read[r2], Write[r2] } with Eq[k], Hash[k] =
        let result = emptyWithCapacity(rc, size(m));
        forEach((k, v) -> put(k, v, result), m);
        result

    ///
    /// Returns an array of all key-value pairs in `m` in insertion order.
    ///
    pub def toArray(rc: Region[r2], m: MutHashMap[k, v, r1]): Array[(k, v), r2] \ { Read[r1], Write[r2] } =
        let len = size(m);
        let arr = Array.empty(rc, len);
        forEachWithIndex((i, k, v) -> Array.put((k, v), i, arr), m);
        arr

    ///
    /// Returns a list of all key-value pairs in `m` in insertion order.
    ///
    pub def toList(m: MutHashMap[k, v, r]): List[(k, v)] \ Read[r] =
        foldRightWithKey((k, v, acc) -> (k, v) :: acc, Nil, m)

    ///
    /// Returns an immutable map containing all key-value pairs from `m`.
    ///
    pub def toMap(m: MutHashMap[k, v, r]): Map[k, v] \ Read[r] with Order[k] =
        foldLeftWithKey((acc, k, v) -> Map.insert(k, v, acc), Map.empty(), m)

    ///
    /// Returns a set containing all key-value pairs from `m`.
    ///
    pub def toSet(m: MutHashMap[k, v, r]): Set[(k, v)] \ Read[r] with Order[k], Order[v] =
        foldLeftWithKey((acc, k, v) -> Set.insert((k, v), acc), Set.empty(), m)

    ///
    /// Returns a vector of all key-value pairs in `m` in insertion order.
    ///
    pub def toVector(m: MutHashMap[k, v, r]): Vector[(k, v)] \ Read[r] = region rc {
        let arr = toArray(rc, m);
        Array.toVector(arr)
    }

    ///
    /// Returns a new mutable hash map containing all key-value pairs from list `l`.
    /// If the list contains duplicate keys, the last occurrence wins.
    ///
    pub def fromList(rc: Region[r], l: List[(k, v)]): MutHashMap[k, v, r] \ { Read[r], Write[r] } with Eq[k], Hash[k] =
        let result = empty(rc);
        List.forEach(match (k, v) -> put(k, v, result), l);
        result

    ///
    /// Returns a new mutable hash map containing all key-value pairs from immutable map `m`.
    ///
    pub def fromMap(rc: Region[r], m: Map[k, v]): MutHashMap[k, v, r] \ { Read[r], Write[r] } with Order[k], Hash[k] =
        let result = empty(rc);
        Map.forEach((k, v) -> put(k, v, result), m);
        result

    ///
    /// Returns a string formed by joining all keys in `m` with `sep`.
    ///
    pub def joinKeys(sep: String, m: MutHashMap[k, v, r]): String \ Read[r] with ToString[k] =
        let strs = foldRightWithKey((k, _v, acc) -> "${k}" :: acc, Nil, m);
        String.intercalate(sep, strs)

    ///
    /// Returns a string formed by joining all values in `m` with `sep`.
    ///
    pub def joinValues(sep: String, m: MutHashMap[k, v, r]): String \ Read[r] with ToString[v] =
        let strs = foldRight((v, acc) -> "${v}" :: acc, Nil, m);
        String.intercalate(sep, strs)

    ///
    /// Returns a string formed by applying `f` to each key-value pair and joining with `sep`.
    ///
    pub def joinWith(f: (k, v) -> String \ ef, sep: String, m: MutHashMap[k, v, r]): String \ { ef, Read[r] } =
        let strs = foldRightWithKey((k, v, acc) -> f(k, v) :: acc, Nil, m);
        String.intercalate(sep, strs)

    ///
    /// Returns a string representation of `m`.
    ///
    pub def toString(m: MutHashMap[k, v, r]): String \ Read[r] with ToString[k], ToString[v] =
        let kvs = foldRightWithKey((k, v, acc) -> "${k} -> ${v}" :: acc, Nil, m);
        let inner = String.intercalate(", ", kvs);
        "MutHashMap#{${inner}}"

}
