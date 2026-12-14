/*
 * Copyright 2019 Magnus Madsen, Esben Bjerre
 *
 * Use of this source code is governed by the Apache 2.0 license
 * that can be found in the LICENSE.md file.
 */

///
/// Type of mutable lists backed by resizable arrays, and its functions.
///
pub mod MutList {
    use Math.Shuffle

    ///
    /// Type of mutable lists backed by resizable arrays.
    ///
    /// Invariant
    ///   - The length is always higher than the total capacity of the array.
    ///   - The capacity of the array is always 8 or more.
    ///
    pub struct MutList[a: Type, r: Region] {
        r:          Region[r],
        mut values: Array[a, r],
        mut length: Int32
    }

    instance Iterable[MutList[a, r1]] {
        type Elm = a
        type Aef = Read[r1]
        pub def iterator(rc: Region[r2], l: MutList[a, r1]): Iterator[a, { Read[r1], Read[r2], Write[r2] }, r2] \ { Read[r1], Write[r2] } = MutList.iterator(rc, l)
    }

    instance ForEach[MutList[a, r]] {
        type Elm = a
        type Aef = Read[r]
        pub def forEach(f: a -> Unit \ ef, l: MutList[a, r]): Unit \ { ef, Read[r] } = MutList.forEach(f, l)
    }

    instance Indexable[MutList[a, r]] {
        type Idx = Int32
        type Elm = a
        type Aef = { Read[r], OutOfBounds }
        pub def get(t: MutList[a, r], i: Int32): a \ { Read[r], OutOfBounds } =
            if (0 <= i and i < MutList.length(t))
                MutList.get(i, t)
            else
                OutOfBounds.outOfBounds("index ${i} is out of bounds for MutList of length ${MutList.length(t)}")
    }

    instance IndexableMut[MutList[a, r]] {
        type Aef = { Read[r], Write[r], OutOfBounds }
        pub def put(t: MutList[a, r], i: Int32, v: a): Unit \ { Read[r], Write[r], OutOfBounds } =
            if (0 <= i and i < MutList.length(t))
                MutList.put(v, i, t)
            else
                OutOfBounds.outOfBounds("index ${i} is out of bounds for MutList of length ${MutList.length(t)}")
    }

    instance Formattable[MutList[a, r]] with Formattable[a] {
        type Aef = { Formattable.Aef[a], Read[r] }

        pub def format(x: MutList[a, r]): RichString \ { Formattable.Aef[a], Read[r] } =
            use RichString.{fromString, joinWith};
            fromString("MutList#{") + joinWith(Formattable.format, fromString(", "), MutList.toList(x)) + fromString("}")
    }

    ///
    /// Constant which stores the minimum capacity of a MutList.
    ///
    pub def minCapacity(): Int32 = 8

    ///
    /// Returns a string representation of the given MutList `l`.
    ///
    pub def toString(l: MutList[a, r]): String \ Read[r] with ToString[a] =
        "MutList#{" + MutList.join(", ", l) + "}"

    ///
    /// Returns an empty mutable list with a default capacity.
    ///
    pub def empty(rc: Region[r]): MutList[a, r] \ Write[r] =
        emptyWithCapacity(rc, minCapacity())

    ///
    /// Returns an empty mutable list with the given capacity rounded up to the
    /// default capacity.
    ///
    pub def emptyWithCapacity(rc: Region[r], capacity: Int32): MutList[a, r] \ Write[r] = {
        let flooredCapacity = Int32.max(capacity, minCapacity());
        new MutList @ rc {r = rc, values = Array.empty(rc, flooredCapacity), length = 0}
    }

    ///
    /// Returns a mutable list of all integers between `b` (inclusive) and `e` (exclusive).
    ///
    /// Returns an empty mutable list if `b >= e`.
    ///
    pub def range(rc: Region[r], b: Int32, e: Int32): MutList[Int32, r] \ Write[r] =
        let minCap = minCapacity();
        let d = e - b;
        let c = Order.max(d, minCap);
        let f = i -> { let x = b + i; if (x < e) x else Reflect.default() };
        new MutList @ rc {r = rc, values = Array.init(rc, f, c), length = d}

    ///
    /// Retrieves the value at position `i` in the mutable list `v`.
    ///
    /// Throws `IndexOutOfBoundsException` if the index is out of bounds.
    ///
    pub def get(i: Int32, v: MutList[a, r]): a \ Read[r] =
        match nth(i, v) {
            case Some(x) => x
            case None    => indexOutOfBounds!("index ${i} is out of bounds for MutList of length ${v->length}")
        }

    ///
    /// Stores the value `x` at position `i` in the mutable list `v`.
    ///
    /// Throws `IndexOutOfBoundsException` if the index is out of bounds.
    ///
    pub def put(x: a, i: Int32, v: MutList[a, r]): Unit \ { Read[r], Write[r] } =
        if (0 <= i and i < v->length)
            Array.put(x, i, v->values)
        else
            indexOutOfBounds!("index ${i} is out of bounds for MutList of length ${v->length}")

    ///
    /// Optionally returns the element at position `i` in the mutable list `v`.
    ///
    pub def nth(i: Int32, v: MutList[a, r]): Option[a] \ Read[r] =
        if (0 <= i and i < v->length)
            Array.nth(i, v->values)
        else
            None

    ///
    /// Returns the number of elements in the given mutable list `v`.
    ///
    pub def length(v: MutList[a, r]): Int32 \ Read[r] =
        v->length

    ///
    /// Returns the number of elements in the given mutable list `v`.
    ///
    pub def size(v: MutList[a, r]): Int32 \ Read[r] = v->length

    ///
    /// Returns `true` if the given mutable list `v` is empty.
    ///
    pub def isEmpty(v: MutList[a, r]): Bool \ Read[r] =
        v->length == 0

    ///
    /// Returns `true` if the given mutable list `v` is non-empty.
    ///
    pub def nonEmpty(v: MutList[a, r]): Bool \ Read[r] = not isEmpty(v)

    ///
    /// Returns `true` if the given element `x` is a member of the given mutable list `v`.
    ///
    pub def memberOf(x: a, v: MutList[a, r]): Bool \ Read[r] with Eq[a] =
        exists(y -> y == x, v)

    ///
    /// Optionally finds the smallest element of `v` according to the `Order` on `a`.
    ///
    /// Returns `None` if `v` is empty.
    ///
    pub def minimum(v: MutList[a, r]): Option[a] \ Read[r] with Order[a] =
        reduceLeft(Order.min, v)

    ///
    /// Optionally finds the smallest element of `v` according to the given comparator `cmp`.
    ///
    /// Returns `None` if `v` is empty.
    ///
    pub def minimumBy(cmp: (a, a) -> Comparison, v: MutList[a, r]): Option[a] \ Read[r] =
        reduceLeft(Order.minBy(cmp), v)

    ///
    /// Optionally finds the largest element of `v` according to the `Order` on `a`.
    ///
    /// Returns `None` if `v` is empty.
    ///
    pub def maximum(v: MutList[a, r]): Option[a] \ Read[r] with Order[a] =
        reduceLeft(Order.max, v)

    ///
    /// Optionally finds the largest element of `v` according to the given comparator `cmp`.
    ///
    /// Returns `None` if `v` is empty.
    ///
    pub def maximumBy(cmp: (a, a) -> Comparison, v: MutList[a, r]): Option[a] \ Read[r] =
        reduceLeft(Order.maxBy(cmp), v)

    ///
    /// Returns the number of elements in the given mutable list `v` that satisfies the given predicate `f`.
    ///
    /// Returns `0` if the given mutable list `v` is empty.
    ///
    pub def count(f: a -> Bool \ ef, v: MutList[a, r]): Int32 \ { ef, Read[r] } =
        foldLeft((acc, x) -> if (f(x)) acc + 1 else acc, 0, v)

    ///
    /// Returns the sum of all elements in the MutList `v`.
    ///
    pub def sum(v: MutList[Int32, r]): Int32 \ Read[r] =
        foldLeft((+), 0, v)

    ///
    /// Returns the sum of all elements in the MutList `v` according to the function `f`.
    ///
    pub def sumWith(f: a -> Int32 \ ef, v: MutList[a, r]): Int32 \ { ef, Read[r] } =
        foldLeft((acc, x) -> acc + f(x), 0, v)

    ///
    /// Returns `true` if the given predicate `f` holds for at least one element of the given mutable list `v`.
    ///
    /// Returns `false` if the given mutable list `v` is empty.
    ///
    pub def exists(f: a -> Bool \ ef, v: MutList[a, r]): Bool \ { ef, Read[r] } =
        def loop(i) = {
            if (i >= v->length)
                false
            else if (f(Array.get(i, v->values)))
                true
            else
                loop(i + 1)
        };
        loop(0)

    ///
    /// Returns `true` if the given predicate `f` holds for all elements of the given mutable list `v`.
    ///
    /// Returns `true` if the given mutable list `v` is empty.
    ///
    pub def forAll(f: a -> Bool \ ef, v: MutList[a, r]): Bool \ { ef, Read[r] } =
        def loop(i) = {
            if (i >= v->length)
                true
            else if (f(Array.get(i, v->values)))
                loop(i + 1)
            else
                false
        };
        loop(0)

    ///
    /// Optionally returns the first element of the given mutable list `v`.
    ///
    /// Returns `None` if the given mutable list `v` is empty.
    ///
    pub def head(v: MutList[a, r]): Option[a] \ Read[r] =
        if (isEmpty(v))
            None
        else
            Array.head(v->values)

    ///
    /// Optionally returns the last element of the given mutable list `v`.
    ///
    /// Returns `None` if the given mutable list `v` is empty.
    ///
    pub def last(v: MutList[a, r]): Option[a] \ Read[r] =
        if (v->length > 0) Some(Array.get(v->length - 1, v->values)) else None

    ///
    /// Alias for `indexOfLeft`
    ///
    pub def indexOf(x: a, v: MutList[a, r]): Option[Int32] \ Read[r] with Eq[a] =
        indexOfLeft(x, v)

    ///
    /// Optionally returns the position of the first occurrence of `x` in `v`
    /// searching from left to right.
    ///
    pub def indexOfLeft(x: a, v: MutList[a, r]): Option[Int32] \ Read[r] with Eq[a] =
        def loop(i) = {
            if (i >= v->length)
                None
            else if (x == Array.get(i, v->values))
                Some(i)
            else
                loop(i + 1)
        };
        loop(0)

    ///
    /// Optionally returns the position of the first occurrence of `x` in `v`
    /// searching from right to left.
    ///
    pub def indexOfRight(x: a, v: MutList[a, r]): Option[Int32] \ Read[r] with Eq[a] =
        def loop(i) = {
            if (i < 0)
                None
            else if (x == Array.get(i, v->values))
                Some(i)
            else
                loop(i - 1)
        };
        loop(v->length - 1)

    ///
    /// Returns the positions of all occurrences of `x` in `v`.
    ///
    pub def indicesOf(x: a, v: MutList[a, r]): Vector[Int32] \ Read[r] with Eq[a] =
        def loop(i, indices) = {
            if (i >= v->length)
                indices
            else if (x == Array.get(i, v->values))
                loop(i + 1, i :: indices)
            else
                loop(i + 1, indices)
        };
        loop(0, Nil) |> List.reverse |> List.toVector

    ///
    /// Returns a range of all valid indices of the mutable list `v`.
    ///
    pub def indices(v: MutList[a, r]): Range[Int32] \ Read[r] = Range.Range(0, v->length)

    ///
    /// Alias for `findLeft`.
    ///
    pub def find(f: a -> Bool, v: MutList[a, r]): Option[a] \ Read[r] =
        findLeft(f, v)

    ///
    /// Optionally returns the left-most element in the given mutable list `v` that satisfies the given predicate `f`.
    ///
    /// Returns `None` if no element satisfies the given predicate `f`.
    /// Returns `None` if the given mutable list `v` is empty.
    ///
    pub def findLeft(f: a -> Bool, v: MutList[a, r]): Option[a] \ Read[r] =
        def loop(i) = {
            if (i >= v->length)
                None
            else {
                let elem = Array.get(i, v->values);
                if (f(elem)) Some(elem) else loop(i + 1)
            }
        };
        loop(0)

    ///
    /// Optionally returns the right-most element in the given mutable list `v` that satisfies the given predicate `f`.
    ///
    /// Returns `None` if no element satisfies the given predicate `f`.
    /// Returns `None` if the given mutable list `v` is empty.
    ///
    pub def findRight(f: a -> Bool, v: MutList[a, r]): Option[a] \ Read[r] =
        def loop(i) = {
            if (i < 0)
                None
            else {
                let elem = Array.get(i, v->values);
                if (f(elem)) Some(elem) else loop(i - 1)
            }
        };
        loop(v->length - 1)

    ///
    /// Alias for `scanLeft`.
    ///
    pub def scan(rc1: Region[r1], f: (b, a) -> b \ ef, s: b, v: MutList[a, r2]): MutList[b, r1] \ { ef, Read[r2], Write[r1] } =
        scanLeft(rc1, f, s, v)

    ///
    /// Accumulates the result of applying `f` to `v` going left to right.
    ///
    pub def scanLeft(rc1: Region[r1], f: (b, a) -> b \ ef, s: b, v: MutList[a, r2]): MutList[b, r1] \ { ef, Read[r2], Write[r1] } =
        let n = v->length + 1;
        let b = Array.repeat(rc1, n, s);
        def loop(i, acc) = {
            if (i >= n)
                ()
            else {
                let s1 = f(acc, Array.get(i - 1, v->values));
                Array.put(s1, i, b);
                loop(i + 1, s1)
            }
        };
        loop(1, s);
        new MutList @ rc1 {r = rc1, values = b, length = n}

    ///
    /// Accumulates the result of applying `f` to `v` going right to left.
    ///
    pub def scanRight(rc1: Region[r1], f: (a, b) -> b \ ef, s: b, v: MutList[a, r2]): MutList[b, r1] \ { ef, Read[r2], Write[r1] } =
        let n = v->length + 1;
        let b = Array.repeat(rc1, n, s);
        def loop(i, acc) = {
            if (i < 0)
                ()
            else {
                let s1 = f(Array.get(i, v->values), acc);
                Array.put(s1, i, b);
                loop(i - 1, s1)
            }
        };
        loop(v->length - 1, s);
        new MutList @ rc1 {r = rc1, values = b, length = n}

    ///
    /// Apply `f` to every element in `v`.
    ///
    pub def map(rc: Region[r2], f: a -> b \ ef, v: MutList[a, r1]): MutList[b, r2] \ { ef, Read[r1], Write[r2] } =
        if (isEmpty(v))
            MutList.empty(rc)
        else {
            let x = f(Array.get(0, v->values));
            let b = Array.repeat(rc, Array.length(v->values), x);
            def loop(i) = {
                if (i >= v->length)
                    ()
                else {
                    Array.put(f(Array.get(i, v->values)), i, b);
                    loop(i + 1)
                }
            };
            loop(1);
            new MutList @ rc {r = rc, values = b, length = v->length}
        }

    ///
    /// Concatenates all the contained MutLists.
    ///
    pub def flatten(rc: Region[r2], v: MutList[MutList[a, r1], r1]): MutList[a, r2] \ { Read[r1], Read[r2], Write[r2] } =
        let rdestIndex = Ref.fresh(rc, 0);
        let size = MutList.sumWith(MutList.length, v);
        let destArray = Array.empty(rc, Int32.max(size, minCapacity()));
        foreach (bs <- v) {
            let destIndex = Ref.get(rdestIndex);
            Array.patch(destIndex, length(bs), bs->values, destArray);
            Ref.put(destIndex + length(bs), rdestIndex)
        };
        new MutList @ rc {r = rc, values = destArray, length = size}

    ///
    /// Apply `f` to every element in `v` and concatenate the results.
    ///
    /// The result is a new mutable list.
    ///
    pub def flatMap(rc: Region[r2], f: a -> MutList[b, r2] \ ef, v: MutList[a, r1]): MutList[b, r2] \ { ef, Read[r1], Read[r2], Write[r2] } =
        map(rc, f, v) |> flatten(rc)

    ///
    /// Returns the result of applying `f` to every element in `v` along with that element's index.
    ///
    pub def mapWithIndex(rc: Region[r2], f: (Int32, a) -> b \ ef, v: MutList[a, r1]): MutList[b, r2] \ { ef, Read[r1], Write[r2] } =
        if (isEmpty(v))
            MutList.empty(rc)
        else {
            let x = f(0, Array.get(0, v->values));
            let b = Array.repeat(rc, Array.length(v->values), x);
            def loop(i) = {
                if (i >= v->length)
                    ()
                else {
                    Array.put(f(i, Array.get(i, v->values)), i, b);
                    loop(i + 1)
                }
            };
            loop(1);
            new MutList @ rc {r = rc, values = b, length = v->length}
        }

    ///
    /// Apply `f` to every element in `v`.
    ///
    pub def transform(f: a -> a, v: MutList[a, r]): Unit \ { Read[r], Write[r] } =
        def loop(i) = {
            if (i >= v->length)
                ()
            else {
                Array.put(f(Array.get(i, v->values)), i, v->values);
                loop(i + 1)
            }
        };
        loop(0)

    ///
    /// Apply `f` to every element in `v` along with that element's index.
    ///
    pub def transformWithIndex(f: (Int32, a) -> a, v: MutList[a, r]): Unit \ { Read[r], Write[r] } =
        def loop(i) = {
            if (i >= v->length)
                ()
            else {
                Array.put(f(i, Array.get(i, v->values)), i, v->values);
                loop(i + 1)
            }
        };
        loop(0)

    ///
    /// Applies `f` to a start value `s` and all elements in `a` going from left to right.
    ///
    /// That is, the result is of the form: `f(...f(f(s, a[0]), a[1])..., xn)`.
    ///
    pub def foldLeft(f: (b, a) -> b \ ef, s: b, v: MutList[a, r]): b \ { ef, Read[r] } =
        def loop(i, acc) = {
            if (i >= v->length)
                acc
            else {
                let s1 = f(acc, Array.get(i, v->values));
                loop(i + 1, s1)
            }
        };
        loop(0, s)

    ///
    /// Applies `f` to a start value `s` and all elements in `v` going from right to left.
    ///
    /// That is, the result is of the form: `f(a[0], ...f(a[n-1], s)...)`.
    ///
    /// The implementation is tail recursive.
    ///
    pub def foldRight(f: (a, b) -> b \ ef, s: b, v: MutList[a, r]): b \ { ef, Read[r] } =
        def loop(i, acc) = {
            if (i < 0)
                acc
            else {
                let s1 = f(Array.get(i, v->values), acc);
                loop(i - 1, s1)
            }
        };
        loop(v->length - 1, s)

    ///
    /// Returns the result of mapping each element and combining the results.
    ///
    pub def foldMap(f: a -> b \ ef, v: MutList[a, r]): b \ { ef, Read[r] } with Monoid[b] =
        foldLeft((acc, x) -> Monoid.combine(acc, f(x)), Monoid.empty(), v)

    ///
    /// Applies `f` to all elements in `v` going from left to right until a single value `v` is obtained. Returns `Some(v)`.
    ///
    /// Returns `None` if `v` is empty.
    ///
    pub def reduceLeft(f: (a, a) -> a \ ef, v: MutList[a, r]): Option[a] \ { ef, Read[r] } =
        foldLeft(
            (acc, x) -> match acc {
                case Some(y) => Some(f(y, x))
                case None    => Some(x)
            },
            None,
            v
        )

    ///
    /// Applies `f` to all elements in `v` going from right to left until a single value `v` is obtained. Returns `Some(v)`.
    ///
    /// Returns `None` if `v` is empty.
    ///
    pub def reduceRight(f: (a, a) -> a \ ef, v: MutList[a, r]): Option[a] \ { ef, Read[r] } =
        foldRight(
            (x, acc) -> match acc {
                case Some(y) => Some(f(x, y))
                case None    => Some(x)
            },
            None,
            v
        )

    ///
    /// Removes all elements from the given mutable list `v`.
    ///
    pub def clear(v: MutList[a, r]): Unit \ { Read[r], Write[r] } =
        v->values = Array.empty(v->r, Array.length(v->values));
        v->length = 0;
        ()

    ///
    /// Returns a shallow copy of the given mutable list `v`.
    /// The capacity of the copy is equal to the length of the list.
    ///
    pub def copy(rc: Region[r2], v: MutList[a, r1]): MutList[a, r2] \ { Read[r1], Write[r2] } =
        if (v->length > minCapacity())
            new MutList @ rc {r = rc, values = Array.copyOfRange(rc, 0, v->length, v->values), length = v->length}
        else
            new MutList @ rc {r = rc, values = Array.copyOfRange(rc, 0, capacity(v), v->values), length = v->length}

    ///
    /// Optionally removes and returns the last element in the given mutable list `v`.
    ///
    pub def pop(v: MutList[a, r]): Option[a] \ { Read[r], Write[r] } =
        let len = v->length;
        if (len > 0)
            let last = Array.get(len - 1, v->values);
            v->length = len - 1;
            Array.put(Reflect.default(), len - 1, v->values);
            compress(v);
            Some(last)
        else
            None

    ///
    /// Inserts the given element `x` at the end of the given mutable list `v`.
    ///
    pub def push(x: a, v: MutList[a, r]): Unit \ { Read[r], Write[r] } =
        if (capacity(v) - v->length == 0) {
            reserve(v->length, v)
        };
        Array.put(x, v->length, v->values);
        v->length = v->length + 1

    ///
    /// Inserts the given element `x` at the given position `i` in the given mutable list `v`.
    ///
    /// Shifts elements as necessary. Possibly expensive operation.
    ///
    /// If the given index `i` exceeds the length of the mutable list, the element is inserted at the last position.
    ///
    pub def insert(x: a, i: Int32, v: MutList[a, r]): Unit \ { Read[r], Write[r] } =
        if (capacity(v) - v->length == 0) {
            reserve(v->length, v)
        };
        let sub = Array.copyOfRange(v->r, i, v->length, v->values);
        Array.updateSequence(i + 1, sub, v->values);
        Array.put(x, i, v->values);
        v->length = v->length + 1

    ///
    /// Removes the element at the given position `i` in the given mutable list `v`.
    ///
    /// Shifts elements as necessary. Possibly expensive operation.
    ///
    /// If the given index `i` exceeds the length of the mutable list, no element is removed.
    ///
    pub def remove(i: Int32, v: MutList[a, r]): Unit \ { Read[r], Write[r] } =
        let n = v->length - 1;
        def loop(i1) = {
            if (i1 < n) {
                Array.put(Array.get(i1 + 1, v->values), i1, v->values);
                loop(i1 + 1)
            } else if (i1 == n) {
                Array.put(Reflect.default(), i1, v->values)
            }
        };
        if (i < v->length) {
            loop(i);
            v->length = n;
            compress(v)
        }

    ///
    /// Appends `xs` to `v` i.e. inserts all elements from `xs` into the end of `v`.
    ///
    pub def pushAll(xs: c, v: MutList[a, r]): Unit \ { ForEach.Aef[c], Read[r], Write[r] } with ForEach[c] where ForEach.Elm[c] ~ a =
        foreach (x <- xs) {
            push(x, v)
        }

    ///
    /// Appends `xs` to `v` i.e. inserts all elements from `xs` into the end of `v`.
    ///
    pub def append(xs: c, v: MutList[a, r]): Unit \ { ForEach.Aef[c], Read[r], Write[r] } with ForEach[c] where ForEach.Elm[c] ~ a =
        pushAll(xs, v)

    ///
    /// Removes all elements from the given mutable list `v` that do not satisfy the given predicate `f`.
    ///
    pub def retain(f: a -> Bool, v: MutList[a, r]): Unit \ { Read[r], Write[r] } =
        let l = MutList.empty(v->r);
        forEach(e -> if (f(e)) { push(e, l) }, v);
        v->values = l->values;
        v->length = length(l);
        ()

    ///
    /// Replaces all occurrences of the `src` with `dst` in the given mutable list `v`.
    ///
    pub def replace(src: {src = a}, dst: {dst = a}, v: MutList[a, r]): Unit \ { Read[r], Write[r] } with Eq[a] =
        transform(e -> if (e == src#src) dst#dst else e, v)

    ///
    /// Reverses the order of the elements in the given mutable list `v`.
    ///
    pub def reverse(v: MutList[a, r]): Unit \ { Read[r], Write[r] } =
        let halflen = v->length / 2;
        def loop(i, j) = {
            if (i >= halflen)
                ()
            else {
                let x = Array.get(i, v->values);
                let y = Array.get(j, v->values);
                Array.put(y, i, v->values);
                Array.put(x, j, v->values);
                loop(i + 1, j - 1)
            }
        };
        loop(0, v->length - 1)

    ///
    /// Shrinks the given mutable list `v` down to a capacity of `n` elements but no less than 8.
    ///
    /// Truncates the mutable list as needed.
    ///
    def shrinkTo(n: Int32, v: MutList[a, r]): Unit \ { Read[r], Write[r] } =
        let minCap = minCapacity();
        let capv = capacity(v);
        if (n < capv and capv != minCap) {
            let newCap = Order.max(n, minCap);
            v->values = Array.copyOfRange(v->r, 0, newCap, v->values);
            v->length = Order.min(v->length, newCap)
        }

    ///
    /// Shrinks the given mutable list `v` to its actual size.
    ///
    pub def shrink(v: MutList[a, r]): Unit \ { Read[r], Write[r] } =
        shrinkTo(v->length, v)

    ///
    /// Truncates the given mutable list `v` to the given length `l`.
    ///
    /// That is, after the operation, the mutable list has length at most `l`.
    ///
    /// If the given length `l` is negative, all elements are removed.
    ///
    pub def truncate(l: Int32, v: MutList[a, r]): Unit \ { Read[r], Write[r] } =
        if (l < 0)
            clear(v)
        else if (l < v->length) {
            let minCap = minCapacity();
            let c = Order.max(l, minCap);
            v->length = l;
            Array.updateSequence(0, v->values, Array.empty(v->r, c))
        }

    ///
    /// Increases the capacity of the given mutable list `v` by at least `n`.
    ///
    /// That is, after the call, the mutable list is guaranteed to have space for at least `n` additional elements.
    ///
    /// The content of the mutable list is unchanged.
    ///
    pub def reserve(n: Int32, v: MutList[a, r]): Unit \ { Read[r], Write[r] } =
        v->values = Array.copyOfRange(v->r, 0, v->length + n, v->values)

    ///
    /// Returns `v` as an immutable list.
    ///
    pub def toList(v: MutList[a, r]): List[a] \ Read[r] =
        foldRight((x, acc) -> x :: acc, Nil, v)

    ///
    /// Returns `v` as an array.
    ///
    pub def toArray(rc1: Region[r1], v: MutList[a, r2]): Array[a, r1] \ { Read[r2], Write[r1] } =
        Array.copyOfRange(rc1, 0, v->length, v->values)

    ///
    /// Returns `xs` as a vector.
    ///
    pub def toVector(xs: MutList[a, r]): Vector[a] \ Read[r] = region rc {
        let arr = Array.empty(rc, length(xs));
        forEachWithIndex((i, x) -> Array.put(x, i, arr), xs);
        Array.toVector(arr)
    }

    ///
    /// Returns the mutable list `xs` as a chain.
    ///
    pub def toChain(xs: MutList[a, r]): Chain[a] \ Read[r] =
        foldLeft((ac, x) -> Chain.snoc(ac, x), Chain.empty(), xs)

    ///
    /// Returns `true` if the mutable lists `v1` and `v2` have the same elements in the same order, i.e. are structurally equal.
    ///
    pub def sameElements(v1: MutList[a, r1], v2: MutList[a, r2]): Bool \ { Read[r1], Read[r2] } with Eq[a] =
        def loop(i) = {
            if (i >= length(v1))
                true
            else if (Array.get(i, v1->values) == Array.get(i, v2->values))
                loop(i + 1)
            else
                false
        };
        if (length(v1) == length(v2)) loop(0) else false

    ///
    /// Returns the concatenation of the string representation
    /// of each element in `v` with `sep` inserted between each element.
    ///
    pub def join(sep: String, v: MutList[a, r]): String \ Read[r] with ToString[a] =
        joinWith(ToString.toString, sep, v)

    ///
    /// Returns the concatenation of the string representation
    /// of each element in `v` according to `f` with `sep` inserted between each element.
    ///
    pub def joinWith(f: a -> String \ ef, sep: String, v: MutList[a, r]): String \ { ef, Read[r] } = region rc {
        use StringBuilder.append;
        let lastSep = String.length(sep);
        let sb = StringBuilder.empty(rc);
        forEach(x -> { append(f(x), sb); append(sep, sb) }, v);
        StringBuilder.toString(sb) |> String.dropRight(lastSep)
    }

    ///
    /// Returns an iterator over `l`.
    ///
    /// Modifying `l` while using an iterator has undefined behavior and is dangerous.
    ///
    pub def iterator(rc: Region[r1], l: MutList[a, r2]): Iterator[a, { Read[r1], Write[r1], Read[r2] }, r1] \ { Write[r1], Read[r2] } =
        let ix = Ref.fresh(rc, 0);
        let len = length(l);
        let next = () -> {
            let i = Ref.get(ix);
            if (i < len) {
                let x = Array.get(i, l->values);
                Ref.put(i + 1, ix);
                Some(x)
            } else {
                None
            }
        };
        Iterator.unfoldWithIter(rc, next)

    ///
    /// Applies `f` to all the elements in `v`.
    ///
    /// Elements that `f` adds to `v` are not visited.
    ///
    pub def forEach(f: a -> Unit \ ef, v: MutList[a, r]): Unit \ { ef, Read[r] } =
        let n = v->length;
        def loop(i) = {
            if (i >= n or i >= v->length)
                ()
            else {
                f(Array.get(i, v->values));
                loop(i + 1)
            }
        };
        loop(0)

    ///
    /// Applies `f` to all the elements in `v` along with that element's index.
    ///
    /// Elements that `f` adds to `v` are not visited.
    ///
    pub def forEachWithIndex(f: (Int32, a) -> Unit \ ef, v: MutList[a, r]): Unit \ { ef, Read[r] } =
        let n = v->length;
        def loop(i) = {
            if (i >= n or i >= v->length)
                ()
            else {
                f(i, Array.get(i, v->values));
                loop(i + 1)
            }
        };
        loop(0)

    ///
    /// Compresses the given mutable list `v` if needed.
    ///
    /// The mutable list will be shrunk to 1/2 of its size if the load factor is less than 1/4.
    ///
    pub def compress(v: MutList[a, r]): Unit \ { Read[r], Write[r] } =
        let c = capacity(v);
        let len = v->length;
        let loadFactor = Int32.toFloat32(len) / Int32.toFloat32(c);
        if (loadFactor < 1.0f32 / 4.0f32 and len > 0) {
            if (len == 1)
                shrinkTo(1, v)
            else
                shrinkTo(c / 2, v)
        }

    ///
    /// Returns the capacity of `v`.
    ///
    def capacity(v: MutList[a, r]): Int32 \ Read[r] =
        Array.length(v->values)

    ///
    /// Sort MutList `v` so that elements are ordered from low to high according to their `Order` instance.
    /// The MutList is mutated in-place.
    ///
    /// The sort is not stable, i.e., equal elements may appear in a different order than in the input `v`.
    ///
    /// The sort implementation is a Quicksort.
    ///
    pub def sort(v: MutList[a, r]): Unit \ { Read[r], Write[r] } with Order[a] =
        sortWith(Order.compare, v)

    ///
    /// Sort MutList `v` so that elements are ordered from low to high according to the `Order` instance for
    /// the values obtained by applying `f` to each element. The MutList is mutated in-place.
    ///
    /// The sort is not stable, i.e., equal elements may appear in a different order than in the input `v`.
    ///
    /// The sort implementation is a Quicksort.
    ///
    pub def sortBy(f: a -> b, v: MutList[a, r]): Unit \ { Read[r], Write[r] } with Order[b] =
        sortWith(Order.compare `on` f, v)

    ///
    /// Sort MutList `v` so that elements are ordered from low to high according to the comparison function `cmp`.
    /// The MutList is mutated in-place.
    ///
    /// The sort is not stable, i.e., equal elements may appear in a different order than in the input `v`.
    ///
    /// The sort implementation is a Quicksort.
    ///
    pub def sortWith(cmp: (a, a) -> Comparison, v: MutList[a, r]): Unit \ { Read[r], Write[r] } =
        Array.sortWithin(cmp, 0, v->length - 1, v->values)

    ///
    /// Shuffles `v` using the Fisher–Yates shuffle.
    ///
    pub def shuffle(rc1: Region[r1], v: MutList[a, r1]): MutList[a, r1] \ { Read[r1], Write[r1], Shuffle } = {
        let a = toArray(rc1, v);
        Array.shuffle(a);
        let ml = MutList.empty(rc1);
        Array.forEach(x -> MutList.push(x, ml), a);
        ml
    }

    ///
    /// Build a mutable list by applying `f` to the seed value `st`.
    ///
    /// `f` should return `Some(a, st1)` to signal a new element `a` and a new seed value `st1`.
    ///
    /// `f` should return `None` to signal the end of building the list.
    ///
    pub def unfold(rc: Region[r], f: s -> Option[(a, s)] \ ef, st: s): MutList[a, r] \ { ef, Read[r], Write[r] } =
        let ml = MutList.empty(rc);
        def loop(sst) = match f(sst) {
            case None           => ml
            case Some((a, st1)) => MutList.push(a, ml); loop(st1)
        };
        loop(st)

    ///
    /// Build a mutable list by applying the function `next` to `()`. `next` is expected to encapsulate
    /// a stateful resource such as a file handle that can be iterated.
    ///
    /// `next` should return `Some(a)` to signal a new element `a`.
    ///
    /// `next` should return `None` to signal the end of building the list.
    ///
    pub def unfoldWithIter(rc: Region[r], next: Unit -> Option[a] \ ef): MutList[a, r] \ { ef, Read[r], Write[r] } =
        let ml = MutList.empty(rc);
        def loop() = match next() {
            case None    => ml
            case Some(x) => MutList.push(x, ml); loop()
        };
        loop()

    ///
    /// Build a mutable list by applying `f` to the initial value `x`.
    ///
    /// `f` should return `Some(a1)` to signal a new element `a1` (which also becomes the next input to `f`).
    ///
    /// `f` should return `None` to signal the end of building the list.
    ///
    pub def iterate(rc: Region[r], f: a -> Option[a] \ ef, x: a): MutList[a, r] \ { ef, Read[r], Write[r] } =
        let ml = MutList.empty(rc);
        def loop(st) = match f(st) {
            case None     => ml
            case Some(a1) => MutList.push(a1, ml); loop(a1)
        };
        loop(x)

}
