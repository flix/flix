/*
 * Copyright 2020 Magnus Madsen
 *
 * Use of this source code is governed by the Apache 2.0 license
 * that can be found in the LICENSE.md file.
 */

///
/// Type of mutable maps, and its functions.
///
pub mod MutMap {

    ///
    /// Type of mutable maps.
    ///
    pub struct MutMap[k: Type, v: Type, r: Region] {
        rc:        Region[r],
        mut inner: Map[k, v]
    }

    instance Indexable[MutMap[k, v, r]] with Order[k] {
        type Idx = k
        type Elm = v
        type Aef = { Read[r], KeyNotFound }

        pub def get(t: MutMap[k, v, r], i: k): v \ { Read[r], KeyNotFound } = {
            match MutMap.get(i, t) {
                case Some(v) => v
                case None    => KeyNotFound.keyNotFound("key not found")
            }
        }
    }

    instance IndexableMut[MutMap[k, v, r]] with Order[k] {
        type Aef = { Read[r], Write[r] }

        pub def put(t: MutMap[k, v, r], i: k, v: v): Unit \ { Read[r], Write[r] } = MutMap.put(i, v, t)
    }

    instance Iterable[MutMap[k, v, r1]] {
        type Elm = (k, v)
        type Aef = Read[r1]
        pub def iterator(rc: Region[r2], m: MutMap[k, v, r1]): Iterator[(k, v), { Read[r1], Read[r2], Write[r2] }, r2] \ { Read[r1], Write[r2] } =
            MutMap.iterator(rc, m)
    }

    instance ForEach[MutMap[k, v, r]] {
        type Elm = (k, v)
        type Aef = Read[r]
        pub def forEach(f: ((k, v)) -> Unit \ ef, m: MutMap[k, v, r]): Unit \ { ef, Read[r] } = MutMap.forEach(k -> v -> f((k, v)), m)
    }

    instance Formattable[MutMap[k, v, r]] with Formattable[k], Formattable[v] {
        type Aef = { Formattable.Aef[k], Formattable.Aef[v], Read[r] }

        pub def format(x: MutMap[k, v, r]): RichString \ { Formattable.Aef[k], Formattable.Aef[v], Read[r] } =
            use RichString.{fromString, joinWith};
            let kvs = MutMap.toList(x) |> List.map(match (k, v) -> Formattable.format(k) + fromString(" => ") + Formattable.format(v));
            fromString("MutMap#{") + joinWith(identity, fromString(", "), kvs) + fromString("}")
    }

    ///
    /// Returns a string representation of the given MutMap `m`.
    ///
    pub def toString(m: MutMap[k, v, r]): String \ Read[r] with ToString[k], ToString[v] =
        "MutMap#{" + MutMap.joinWith((k, v) -> "${k} => ${v}", ", ", m) + "}"

    ///
    /// Returns a fresh empty mutable map.
    ///
    pub def empty(rc: Region[r]): MutMap[k, v, r] \ Write[r] =
        new MutMap @ rc {rc = rc, inner = Map.empty()}

    ///
    /// Returns the singleton map where key `k` is mapped to value `v`.
    ///
    pub def singleton(rc: Region[r], k: k, v: v): MutMap[k, v, r] \ Write[r] with Order[k] =
        new MutMap @ rc {rc = rc, inner = Map.singleton(k, v)}

    ///
    /// Returns `true` if and only if the mutable map `m` contains the key `k`.
    ///
    pub def memberOf(k: k, m: MutMap[k, v, r]): Bool \ Read[r] with Order[k] =
        Map.memberOf(k, m->inner)

    ///
    /// Returns `true` if and only if `m` is the empty map.
    ///
    pub def isEmpty(m: MutMap[k, v, r]): Bool \ Read[r] =
        Map.isEmpty(m->inner)

    ///
    /// Returns `true` if and only if `m` is a non-empty map.
    ///
    pub def nonEmpty(m: MutMap[k, v, r]): Bool \ Read[r] = not isEmpty(m)

    ///
    /// Optionally finds `k -> v` where `k` is the smallest key according to the `Order` instance of `k`.
    ///
    /// Returns `None` if `m` is empty.
    ///
    pub def minimumKey(m: MutMap[k, v, r]): Option[(k, v)] \ Read[r] =
        Map.minimumKey(m->inner)

    ///
    /// Optionally finds `k => v` where `k` is the smallest key according to the given comparator `cmp`.
    ///
    /// Returns `None` if `m` is empty.
    ///
    /// Purity reflective: Runs in parallel when given a pure function `cmp`.
    ///
    pub def minimumKeyBy(cmp: (k, k) -> Comparison \ ef, m: MutMap[k, v, r]): Option[(k, v)] \ { ef, Read[r] } =
        Map.minimumKeyBy(cmp, m->inner)

    ///
    /// Optionally finds `k => v` where `v` is the smallest value.
    ///
    /// Returns `None` if `m` is empty.
    ///
    @Parallel
    pub def minimumValue(m: MutMap[k, v, r]): Option[(k, v)] \ Read[r] with Order[v] =
        Map.minimumValue(m->inner)

    ///
    /// Optionally finds `k => v` where `v` is the smallest value according to the given comparator `cmp`.
    ///
    /// Returns `None` if `m` is empty.
    ///
    /// Purity reflective: Runs in parallel when given a pure function `cmp`.
    ///
    pub def minimumValueBy(cmp: (v, v) -> Comparison \ ef, m: MutMap[k, v, r]): Option[(k, v)] \ { ef, Read[r] } =
        Map.minimumValueBy(cmp, m->inner)

    ///
    /// Optionally finds `k => v` where `k` is the largest key according to the `Order` instance of `k`.
    ///
    /// Returns `None` if `m` is empty.
    ///
    pub def maximumKey(m: MutMap[k, v, r]): Option[(k, v)] \ Read[r] =
        Map.maximumKey(m->inner)

    ///
    /// Optionally finds `k => v` where `k` is the largest key according to the given comparator `cmp`.
    ///
    /// Returns `None` if `m` is empty.
    ///
    /// Purity reflective: Runs in parallel when given a pure function `f`.
    ///
    pub def maximumKeyBy(cmp: (k, k) -> Comparison \ ef, m: MutMap[k, v, r]): Option[(k, v)] \ { ef, Read[r] } =
        Map.maximumKeyBy(cmp, m->inner)

    ///
    /// Optionally finds `k => v` where `v` is the largest value.
    ///
    /// Returns `None` if `m` is empty.
    ///
    @Parallel
    pub def maximumValue(m: MutMap[k, v, r]): Option[(k, v)] \ Read[r] with Order[v] =
        Map.maximumValue(m->inner)

    ///
    /// Optionally finds `k => v` where `v` is the largest value according to the given comparator `cmp`.
    ///
    /// Returns `None` if `m` is empty.
    ///
    /// Purity reflective: Runs in parallel when given a pure function `cmp`.
    ///
    pub def maximumValueBy(cmp: (v, v) -> Comparison \ ef, m: MutMap[k, v, r]): Option[(k, v)] \ { ef, Read[r] } =
        Map.maximumValueBy(cmp, m->inner)

    ///
    /// Returns the keys of the mutable map `m`.
    ///
    pub def keysOf(m: MutMap[k, v, r]): Set[k] \ Read[r] with Order[k] =
        Map.keysOf(m->inner)

    ///
    /// Returns the values of the mutable map `m`.
    ///
    pub def valuesOf(m: MutMap[k, v, r]): List[v] \ Read[r] =
        Map.valuesOf(m->inner)

    ///
    /// Returns the number of keys in the mutable map `m`.
    ///
    pub def size(m: MutMap[k, v, r]): Int32 \ Read[r] =
        Map.size(m->inner)

    ///
    /// Returns `Some(v)` if `k -> v` is in the mutable map `m`.
    ///
    /// Otherwise returns `None`.
    ///
    pub def get(k: k, m: MutMap[k, v, r]): Option[v] \ Read[r] with Order[k] =
        Map.get(k, m->inner)

    ///
    /// Returns `v` if `k -> v` is in the mutable map `m`.
    ///
    /// Otherwise returns `d`.
    ///
    pub def getWithDefault(k: k, d: v, m: MutMap[k, v, r]): v \ Read[r] with Order[k] =
        Map.getWithDefault(k, d, m->inner)

    ///
    /// Returns the value associated with key `k` in the mutable map `m`.
    ///
    /// Aborts if the key is not present.
    ///
    pub def getOrAbort(k: k, m: MutMap[k, v, r]): v \ { Read[r], Abort } with Order[k] =
        Map.getOrAbort(k, m->inner)

    ///
    /// Updates the mutable map `m` with the binding `k -> v`. Replaces any existing binding.
    ///
    pub def put(k: k, v: v, m: MutMap[k, v, r]): Unit \ { Read[r], Write[r] } with Order[k] =
        m->inner = Map.insert(k, v, m->inner)

    ///
    /// Adds all key-value pairs in the collection `kvs` to the mutable map `m`.
    ///
    pub def putAll(kvs: t, m: MutMap[k, v, r]): Unit \ { ForEach.Aef[t], Read[r], Write[r] } with Order[k], ForEach[t] where ForEach.Elm[t] ~ (k, v) =
        foreach ((k, v) <- kvs) {
            put(k, v, m)
        }

    ///
    /// Updates the mutable map `m` with the binding `k -> f(v, v1)` if `k -> v1` is in `m`.
    ///
    /// Otherwise updates the mutable map `m` with the binding `k -> v`.
    ///
    pub def putWith(f: (v, v) -> v \ ef, k: k, v: v, m: MutMap[k, v, r]): Unit \ { ef, Read[r], Write[r] } with Order[k] =
        putWithKey((_, v1, v2) -> f(v1, v2), k, v, m)

    ///
    /// Updates the mutable map `m` with the binding `k -> f(k, v, v1)` if `k -> v1` is in `m`.
    ///
    /// Otherwise updates the mutable map `m` with the binding `k -> v`.
    ///
    pub def putWithKey(f: (k, v, v) -> v \ ef, k: k, v: v, m: MutMap[k, v, r]): Unit \ { ef, Read[r], Write[r] } with Order[k] =
        m->inner = Map.insertWithKey(f, k, v, m->inner)

    ///
    /// Updates the mutable map `m` with `k -> f(v)` if `k -> v` is in `m`.
    ///
    /// Otherwise leaves the map is unchanged.
    ///
    pub def adjust(f: v -> v \ ef, k: k, m: MutMap[k, v, r]): Unit \ { ef, Read[r], Write[r] } with Order[k] =
        adjustWithKey((_, v1) -> f(v1), k, m)

    ///
    /// Updates the mutable map `m` with `k -> f(k, v)` if `k -> v` is in `m`.
    ///
    /// Otherwise leaves the map is unchanged.
    ///
    pub def adjustWithKey(f: (k, v) -> v \ ef, k: k, m: MutMap[k, v, r]): Unit \ { ef, Read[r], Write[r] } with Order[k] =
        m->inner = Map.adjustWithKey(f, k, m->inner)

    ///
    /// Removes all mappings from the mutable map `m`.
    ///
    pub def clear(m: MutMap[k, v, r]): Unit \ Write[r] =
        m->inner = Map.empty()

    ///
    /// Returns `v` if `k -> v` is in the mutable map `m`.
    ///
    /// Otherwise updates the mutable map `m` with a new mapping `k -> d` and returns d.
    ///
    pub def getOrElsePut(k: k, d: v, m: MutMap[k, v, r]): v \ { Read[r], Write[r] } with Order[k] =
        match Map.get(k, m->inner) {
            case None    => m->inner = Map.insert(k, d, m->inner); d
            case Some(v) => v
        }

    ///
    /// Merges the mutable map `m1` into the mutable map `m2` in a left-biased manner.
    ///
    /// That is, key collisions are resolved by taking the mapping from `m1`.
    ///
    pub def merge(m1: MutMap[k, v, r1], m2: MutMap[k, v, r2]): Unit \ { Read[r1], Read[r2], Write[r2] } with Order[k] =
        mergeWithKey((_, v1, _) -> v1, m1, m2)

    ///
    /// Merges the mutable map `m1` into the mutable map `m2` where key collisions are resolved with the merge function `f`.
    ///
    pub def mergeWith(f: (v, v) -> v \ ef, m1: MutMap[k, v, r1], m2: MutMap[k, v, r2]): Unit \ { ef, Read[r1], Read[r2], Write[r2] } with Order[k] =
        mergeWithKey(_ -> f, m1, m2)

    ///
    /// Merges the mutable map `m1` into the mutable map `m2` where key collisions are resolved with the merge function `f`, taking both the key and values.
    ///
    pub def mergeWithKey(f: (k, v, v) -> v \ ef, m1: MutMap[k, v, r1], m2: MutMap[k, v, r2]): Unit \ { ef, Read[r1], Read[r2], Write[r2] } with Order[k] =
        m2->inner = Map.unionWithKey(f, m1->inner, m2->inner)

    ///
    /// Removes all mappings `k -> v` from the mutable map `m` where `v` does not satisfy the predicate function `f`.
    ///
    /// The function `f` must be pure.
    ///
    pub def refine(f: v -> Bool, m: MutMap[k, v, r]): Unit \ { Read[r], Write[r] } with Order[k] =
        refineWithKey(_ -> f, m)

    ///
    /// Removes all mappings `k -> v` from the mutable map `m` where `(k, v)` does not satisfy the predicate function `f`.
    ///
    /// The function `f` must be pure.
    ///
    pub def refineWithKey(f: (k, v) -> Bool, m: MutMap[k, v, r]): Unit \ { Read[r], Write[r] } with Order[k] =
        m->inner = Map.filterWithKey(f, m->inner)

    ///
    /// Removes the mapping `k` from the mutable map `m`.
    ///
    /// Leaves the map unchanged if the mutable map `m` does not contain any mapping for `k`.
    ///
    pub def remove(k: k, m: MutMap[k, v, r]): Unit \ { Read[r], Write[r] } with Order[k] =
        m->inner = Map.remove(k, m->inner)

    ///
    /// Applies the function `f` to every value in the mutable map `m`.
    ///
    pub def transform(f: v -> v \ ef, m: MutMap[k, v, r]): Unit \ { ef, Read[r], Write[r] } with Order[k] =
        m->inner = Map.map(f, m->inner)

    ///
    /// Applies the function `f` to every value in the mutable map `m`.
    ///
    pub def transformWithKey(f: (k, v) -> v \ ef, m: MutMap[k, v, r]): Unit \ { ef, Read[r], Write[r] } with Order[k] =
        m->inner = Map.mapWithKey(f, m->inner)

    ///
    /// Returns `true` if and only if all mappings in the mutable map `m1` occur in the mutable map `m2`.
    ///
    pub def isSubmapOf(m1: MutMap[k, v, r1], m2: MutMap[k, v, r2]): Bool \ { Read[r1], Read[r2] } with Order[k], Eq[v] =
        Map.isSubmapOf(m1->inner, m2->inner)

    ///
    /// Returns `true` if and only if all mappings in the mutable map `m1` occur in the mutable map `m2` and `m1 != m2`.
    ///
    pub def isProperSubmapOf(m1: MutMap[k, v, r1], m2: MutMap[k, v, r2]): Bool \ { Read[r1], Read[r2] } with Order[k], Eq[v] =
        Map.isProperSubmapOf(m1->inner, m2->inner)

    ///
    /// Alias for `findLeft`.
    ///
    /// The function `f` must be pure.
    ///
    pub def find(f: (k, v) -> Bool, m: MutMap[k, v, r]): Option[(k, v)] \ Read[r] =
        findLeft(f, m)

    ///
    /// Optionally returns the first mapping of the mutable map `m` that satisfies the predicate function `f` when searching from left to right.
    ///
    /// The function `f` must be pure.
    ///
    pub def findLeft(f: (k, v) -> Bool, m: MutMap[k, v, r]): Option[(k, v)] \ Read[r] =
        Map.findLeft(f, m->inner)

    ///
    /// Optionally returns the first mapping of the mutable map `m` that satisfies the predicate function `f` when searching from right to left.
    ///
    /// The function `f` must be pure.
    ///
    pub def findRight(f: (k, v) -> Bool, m: MutMap[k, v, r]): Option[(k, v)] \ Read[r] =
        Map.findRight(f, m->inner)

    ///
    /// Returns a map with mappings `k => f(v)` for every `k => v` in `m`.
    ///
    /// Purity reflective: Runs in parallel when given a pure function `f`.
    ///
    pub def map(rc: Region[r2], f: v1 -> v2 \ ef, m: MutMap[k, v1, r1]): MutMap[k, v2, r2] \ { ef, Read[r1], Write[r2] } =
        mapWithKey(rc, _ -> f, m)

    ///
    /// Returns a map with mappings `k => f(k, v)` for every `k => v` in `m`.
    ///
    /// Purity reflective: Runs in parallel when given a pure function `f`.
    ///
    pub def mapWithKey(rc: Region[r2], f: (k, v1) -> v2 \ ef, m: MutMap[k, v1, r1]): MutMap[k, v2, r2] \ { ef, Read[r1], Write[r2] } =
        new MutMap @ rc {rc = rc, inner = Map.mapWithKey(f, m->inner)}

    ///
    /// Alias for `foldLeftWithKey`.
    ///
    pub def foldWithKey(f: (b, k, v) -> b \ ef, i: b, m: MutMap[k, v, r]): b \ { ef, Read[r] } =
        foldLeftWithKey(f, i, m)

    ///
    /// Applies `f` to a start value `i` and all values in the mutable map `m` going from left to right.
    ///
    /// That is, the result is of the form: `f(...f(f(i, v1), v2)..., vn)`.
    ///
    pub def foldLeft(f: (b, v) -> b \ ef, i: b, m: MutMap[k, v, r]): b \ { ef, Read[r] } =
        Map.foldLeft(f, i, m->inner)

    ///
    /// Applies `f` to a start value `i` and all key-value pairs in the mutable map `m` going from left to right.
    ///
    /// That is, the result is of the form: `f(...f(k2, f(k1, i, v1), v2)..., vn)`.
    ///
    pub def foldLeftWithKey(f: (b, k, v) -> b \ ef, i: b, m: MutMap[k, v, r]): b \ { ef, Read[r] } =
        Map.foldLeftWithKey(f, i, m->inner)

    ///
    /// Applies `f` to a start value `s` and all values in the mutable map `m` going from right to left.
    ///
    /// That is, the result is of the form: `f(v1, ...f(vn-1, f(vn, s)))`.
    ///
    pub def foldRight(f: (v, b) -> b \ ef, s: b, m: MutMap[k, v, r]): b \ { ef, Read[r] } =
        foldRightWithKey((_, v, b) -> f(v, b), s, m)

    ///
    /// Applies `f` to a start value `s` and all key-value pairs in the mutable map `m` going from right to left.
    ///
    /// That is, the result is of the form: `f(k1, v1, ...f(kn-1, vn-1, f(kn, vn, s)))`.
    ///
    pub def foldRightWithKey(f: (k, v, b) -> b \ ef, s: b, m: MutMap[k, v, r]): b \ { ef, Read[r] } =
        Map.foldRightWithKey(f, s, m->inner)

    ///
    /// Applies `f` to all values in the mutable map `m` going from left to right until a single value `v` is obtained. Returns `Some(v)`.
    ///
    /// That is, the result is of the form: `Some(f(...f(f(v1, v2), v3)..., vn))`
    ///
    /// Returns `None` if `m` is the empty map.
    ///
    pub def reduceLeft(f: (v, v) -> v \ ef, m: MutMap[k, v, r]): Option[v] \ { ef, Read[r] } =
        Map.reduceLeft(f, m->inner)

    ///
    /// Applies `f` to all mappings in the mutable map `m` going from left to right until a single mapping `(k, v)` is obtained. Returns `Some((k, v))`.
    ///
    /// That is, the result is of the form: `Some(f(...f(f(k1, v1, k2, v2), k3, v3)..., kn, vn))`
    ///
    /// Returns `None` if `m` is the empty map.
    ///
    pub def reduceLeftWithKey(f: (k, v, k, v) -> (k, v) \ ef, m: MutMap[k, v, r]): Option[(k, v)] \ { ef, Read[r] } =
        Map.reduceLeftWithKey(f, m->inner)

    ///
    /// Applies `f` to all values in the mutable map `m` going from right to left until a single value `v` is obtained. Returns `Some(v)`.
    ///
    /// That is, the result is of the form: `Some(f(v1, ...f(vn-2, f(vn-1, vn))...))`
    ///
    /// Returns `None` if `m` is the empty map.
    ///
    pub def reduceRight(f: (v, v) -> v \ ef, m: MutMap[k, v, r]): Option[v] \ { ef, Read[r] } =
        Map.reduceRight(f, m->inner)

    ///
    /// Applies `f` to all mappings in the mutable map `m` going from right to left until a single mapping `(k, v)` is obtained. Returns `Some((k, v))`.
    ///
    /// That is, the result is of the form: `Some(f(k1, v1, ...f(kn-2, vn-2, f(kn-1, vn-1, kn, vn))...))`
    ///
    /// Returns `None` if `m` is the empty map.
    ///
    pub def reduceRightWithKey(f: (k, v, k, v) -> (k, v) \ ef, m: MutMap[k, v, r]): Option[(k, v)] \ { ef, Read[r] } =
        Map.reduceRightWithKey(f, m->inner)

    ///
    /// Returns the number of mappings in the mutable map `m` that satisfy the predicate function `f`.
    ///
    /// Purity reflective: Runs in parallel when given a pure function `f`.
    ///
    pub def count(f: (k, v) -> Bool \ ef, m: MutMap[k, v, r]): Int32 \ { ef, Read[r] } =
        Map.count(f, m->inner)

    ///
    /// Returns `true` if and only if at least one mapping in the mutable map `m` satisfies the predicate function `f`.
    ///
    /// Returns `false` if `m` is the empty map.
    ///
    pub def exists(f: (k, v) -> Bool \ ef, m: MutMap[k, v, r]): Bool \ { ef, Read[r] } =
        Map.exists(f, m->inner)

    ///
    /// Returns `true` if and only if all mappings in the mutable map `m` satisfy the predicate function `f`.
    ///
    /// Returns `true` if `m` is the empty map.
    ///
    pub def forAll(f: (k, v) -> Bool \ ef, m: MutMap[k, v, r]): Bool \ { ef, Read[r] } =
        Map.forAll(f, m->inner)

    ///
    /// Returns a shallow copy of the mutable map `m`.
    ///
    pub def copy(rc: Region[r2], m: MutMap[k, v, r1]): MutMap[k, v, r2] \ { Read[r1], Write[r2] } =
        new MutMap @ rc {rc = rc, inner = m->inner}

    ///
    /// Returns the mutable map `m` as an immutable map.
    ///
    pub def toMap(m: MutMap[k, v, r]): Map[k, v] \ Read[r] =
        m->inner

    ///
    /// Returns the mutable map `m` as a list of key-value pairs.
    ///
    pub def toList(m: MutMap[k, v, r]): List[(k, v)] \ Read[r] =
        Map.toList(m->inner)

    ///
    /// Returns the mutable map `m` as a vector of key-value pairs.
    ///
    pub def toVector(m: MutMap[k, v, r]): Vector[(k, v)] \ Read[r] =
        Map.toVector(m->inner)

    ///
    /// Returns the mutable map `m` as an array of key-value pairs.
    ///
    pub def toArray(rc: Region[r2], m: MutMap[k, v, r1]): Array[(k, v), r2] \ { Read[r1], Write[r2] } =
        Map.toArray(rc, m->inner)

    ///
    /// Returns the mutable map `m` as a set of key-value pairs.
    ///
    pub def toSet(m: MutMap[k, v, r]): Set[(k, v)] \ Read[r] with Order[k], Order[v] =
        Map.toSet(m->inner)

    ///
    /// Applies `f` to all the `(key, value)` pairs in the mutable map `m`.
    ///
    pub def forEach(f: (k, v) -> Unit \ ef, m: MutMap[k, v, r]): Unit \ { ef, Read[r] } =
        Map.forEach(f, m->inner)

    ///
    /// Apply the effectful function `f` to all the `(key, value)` pairs in the mutable map `m`
    /// along with that element's index.
    ///
    pub def forEachWithIndex(f: (Int32, k, v) -> Unit \ ef, m: MutMap[k, v, r]): Unit \ { ef, Read[r] } = region rc {
        let ix = Ref.fresh(rc, 0);
        forEach((k, v) -> { let i = Ref.get(ix); f(i, k, v); Ref.put(i + 1, ix) }, m)
    }

    ///
    /// Returns an iterator over all key-value pairs in `m`.
    ///
    pub def iterator(rc: Region[r1], m: MutMap[k, v, r2]): Iterator[(k, v), { Read[r1], Write[r1], Read[r2] }, r1] \ { Write[r1], Read[r2] } =
        Map.iterator(rc, m->inner) |> Iterator.map(x -> x)

    ///
    /// Returns an iterator over keys in `m`.
    ///
    pub def iteratorKeys(rc: Region[r1], m: MutMap[k, v, r2]): Iterator[k, { Read[r1], Write[r1], Read[r2] }, r1] \ { Write[r1], Read[r2] } =
        Map.iteratorKeys(rc, m->inner) |> Iterator.map(x -> x)

    ///
    /// Returns an iterator over values in `m`.
    ///
    pub def iteratorValues(rc: Region[r1], m: MutMap[k, v, r2]): Iterator[v, { Read[r1], Write[r1], Read[r2] }, r1] \ { Write[r1], Read[r2] } =
        Map.iteratorValues(rc, m->inner) |> Iterator.map(x -> x)

    ///
    /// Extracts a range of key-value pairs from the mutable map `m`.
    ///
    /// That is, the result is a list of all pairs `(k, v)` where `p(k)` returns `Equal`.
    ///
    pub def rangeQuery(p: k -> Comparison \ ef, m: MutMap[k, v, r]): List[(k, v)] \ { ef, Read[r] } =
        Map.rangeQuery(p, m->inner)

    ///
    /// Applies `f` to all key-value pairs `(k, v)` in the mutable map `m` where `p(k)` returns `EqualTo`.
    ///
    pub def rangeQueryWith(p: k -> Comparison \ ef1, f: (k, v) -> Unit \ ef2, m: MutMap[k, v, r]): Unit \ { ef1, ef2, Read[r] } =
        Map.rangeQueryWith(p, f, m->inner)

    ///
    /// Returns `true` if MutMaps `a` and `b` have the same elements, i.e. are structurally equal.
    ///
    pub def sameElements(a: MutMap[k, v, r1], b: MutMap[k, v, r2]): Bool \ { Read[r1], Read[r2] } with Order[k], Eq[v] =
        (MutMap.isSubmapOf(a, b) and MutMap.isSubmapOf(b, a))

    ///
    /// Returns the concatenation of the string representation of each key `k`
    /// in `m` with `sep` inserted between each element.
    ///
    pub def joinKeys(sep: String, m: MutMap[k, v, r]): String \ Read[r] with ToString[k] =
        Map.joinKeys(sep, m->inner)

    ///
    /// Returns the concatenation of the string representation of each value `v`
    /// in `m` with `sep` inserted between each element.
    ///
    pub def joinValues(sep: String, m: MutMap[k, v, r]): String \ Read[r] with ToString[v] =
        Map.joinValues(sep, m->inner)

    ///
    /// Returns the concatenation of the string representation of each key-value pair
    /// `k => v` in `m` according to `f` with `sep` inserted between each element.
    ///
    pub def joinWith(f: (k, v) -> String \ ef, sep: String, m: MutMap[k, v, r]): String \ { ef, Read[r] } =
        Map.joinWith(f, sep, m->inner)

}
