/*
 * Copyright 2021 Jakob Schneider Villumsen
 *
 * Use of this source code is governed by the Apache 2.0 license
 * that can be found in the LICENSE.md file.
 */

///
/// Type of mutable double-ended queues, and its functions.
///
pub mod MutDeque {
    use Math.Shuffle

    ///
    /// Type of mutable double-ended queues.
    ///
    /// Explanation of component types (from left to right):
    /// The 1st component is a reference the backing array.
    /// The 2nd component is a reference to the front index.
    /// The 3rd component is a reference to the back index.
    ///
    /// If front == back then the deque is empty.
    /// Otherwise, the front index always points to an element (going counter-clockwise)
    /// and the back index always points to the first empty index (going clockwise).
    ///
    pub struct MutDeque[a: Type, r: Region] {
        r:          Region[r],
        mut values: Array[a, r],
        mut front:  Int32,
        mut back:   Int32
    }

    instance Iterable[MutDeque[a, r1]] {
        type Elm = a
        type Aef = Read[r1]
        pub def iterator(rc: Region[r2], md: MutDeque[a, r1]): Iterator[a, { Read[r1], Read[r2], Write[r2] }, r2] \ { Read[r1], Write[r2] } = MutDeque.iterator(rc, md)
    }

    instance ForEach[MutDeque[a, r]] {
        type Elm = a
        type Aef = Read[r]
        pub def forEach(f: a -> Unit \ ef, md: MutDeque[a, r]): Unit \ { ef, Read[r] } = MutDeque.forEach(f, md)
    }

    instance Formattable[MutDeque[a, r]] with Formattable[a] {
        type Aef = { Formattable.Aef[a], Read[r] }

        pub def format(x: MutDeque[a, r]): RichString \ { Formattable.Aef[a], Read[r] } =
            use RichString.{fromString, joinWith};
            fromString("MutDeque#{") + joinWith(Formattable.format, fromString(", "), MutDeque.toList(x)) + fromString("}")
    }

    ///
    /// Constant denoting the minimum allowed capacity of the backing array.
    ///
    def minCapacity(): Int32 = 8

    ///
    /// Constant denoting the smallest valid load factor.
    ///
    /// The load factor is the ratio between number of elements in the array and its total capacity.
    /// I.e. `(number of elements) / capacity`.
    ///
    /// If the load factor falls below or is equal to `minLoadFactor` the array should be compressed.
    ///
    def minLoadFactor(): Float32 = 1.0f32 / 4.0f32

    ///
    /// Constant denoting the largest valid load factor.
    ///
    /// The load factor is the ratio between number of elements in the array and its total capacity.
    /// I.e. `(number of elements) / capacity`.
    ///
    /// If the load factor exceeds or is equal to `maxLoadFactor` the array should be expanded.
    ///
    def maxLoadFactor(): Float32 = 3.0f32 / 4.0f32

    ///
    /// Returns a string representation of the given MutDeque `d`.
    ///
    pub def toString(d: MutDeque[a, r]): String \ Read[r] with ToString[a] =
        "MutDeque#{" + MutDeque.join(", ", d) + "}"

    ///
    /// Returns an empty MutDeque.
    ///
    pub def empty(rc: Region[r]): MutDeque[a, r] \ Write[r] =
        emptyWithCapacity(rc, minCapacity())

    ///
    /// Returns an empty mutable deque with the given capacity rounded up to the
    /// default capacity.
    ///
    pub def emptyWithCapacity(rc: Region[r], capacity: Int32): MutDeque[a, r] \ Write[r] = {
        let flooredCapacity = Int32.max(capacity, minCapacity());
        new MutDeque @ rc {r = rc, values = Array.empty(rc, flooredCapacity), front = 0, back = 0}
    }

    ///
    /// Returns the number of elements in `d`.
    ///
    pub def size(d: MutDeque[a, r]): Int32 \ Read[r] =
        computeSize(capacity(d), d->front, d->back)

    ///
    /// Returns a range of all valid indices of the mutable deque `d`.
    ///
    pub def indices(d: MutDeque[a, r]): Range[Int32] \ Read[r] = Range.Range(0, size(d))

    ///
    /// Returns the size of a MutDeque, where `l` = array length, `f` = front index, `b` = back index.
    ///
    def computeSize(c: Int32, f: Int32, b: Int32): Int32 =
        if (f <= b)
            // The elements laid out without "wrapping around" the array.
            b - f
        else
            c - (f - b) // Subtract the complement of number of elements from the capacity

    ///
    /// Returns `true` if `d` is empty.
    ///
    pub def isEmpty(d: MutDeque[a, r]): Bool \ Read[r] =
        d->front == d->back

    ///
    /// Returns `true` if `d` is non-empty.
    ///
    pub def nonEmpty(d: MutDeque[a, r]): Bool \ Read[r] = not isEmpty(d)

    ///
    /// Returns the sum of all elements in the deque `d`.
    ///
    pub def sum(d: MutDeque[Int32, r]): Int32 \ Read[r] =
        sumWith(identity, d)

    ///
    /// Returns the sum of all elements in the deque `d` according to the function `f`.
    ///
    pub def sumWith(f: a -> Int32 \ ef, d: MutDeque[a, r]): Int32 \ { ef, Read[r] } =
        foldLeft((acc, x) -> f(x) + acc, 0, d)

    ///
    /// Applies `f` to a start value `s` and all elements in `d` going from left to right.
    ///
    /// That is, the result is of the form: `f(...f(f(s, x1), x2)..., xn)`.
    ///
    pub def foldLeft(f: (b, a) -> b \ ef, s: b, d: MutDeque[a, r]): b \ { ef, Read[r] } =
        let c = capacity(d);
        def loop(i, e, acc) =
            if (i == e)
                acc
            else
                loop((i + 1) `Int32.modulo` c, e, f(acc, Array.get(i, d->values)));
        loop(d->front, d->back, s)

    ///
    /// Applies `f` to a start value `s` and all elements in `d` going from right to left.
    ///
    /// That is, the result is of the form: `f(x1, ...f(xn-1, f(xn, s))...)`.
    ///
    pub def foldRight(f: (a, b) -> b \ ef, s: b, d: MutDeque[a, r]): b \ { ef, Read[r] } =
        let c = capacity(d);
        def loop(i, e, acc) =
            if (i == e)
                acc
            else {
                let j = (i - 1) `Int32.modulo` c;
                loop(j, e, f(Array.get(j, d->values), acc))
            };
        loop(d->back, d->front, s)

    ///
    /// Returns the result of mapping each element and combining the results.
    ///
    pub def foldMap(f: a -> b \ ef, d: MutDeque[a, r]): b \ { ef, Read[r] } with Monoid[b] =
        foldLeft((acc, x) -> Monoid.combine(acc, f(x)), Monoid.empty(), d)

    ///
    /// Returns `Some(x)` where `x` is the element at the front. Returns `None` if `d` is empty.
    ///
    pub def popFront(d: MutDeque[a, r]): Option[a] \ { Read[r], Write[r] } =
        if (isEmpty(d)) {
            None
        } else {
            // Get the element `x` at the front, update index, optionally compress array, return `Some(x)`.
            let x = Array.get(d->front, d->values);
            d->front = (d->front + 1) `Int32.modulo` capacity(d);
            compress(d);
            Some(x)
        }

    ///
    /// Returns `Some(x)` where `x` is the element at the back. Returns `None` if `d` is empty.
    ///
    pub def popBack(d: MutDeque[a, r]): Option[a] \ { Read[r], Write[r] } =
        if (isEmpty(d)) {
            None
        } else {
            // Update index such that back points to a valid element `x`, get element, optionally compress array, return `Some(x)`.
            let b1 = (d->back - 1) `Int32.modulo` capacity(d);
            let x = Array.get(b1, d->values);
            d->back = b1;
            compress(d);
            Some(x)
        }

    ///
    /// Pushes `x` to the front of `d`.
    ///
    pub def pushFront(x: a, d: MutDeque[a, r]): Unit \ { Read[r], Write[r] } =
        // Update index such that it points to an empty index. This will never overlap with the back index.
        let f1 = (d->front - 1) `Int32.modulo` capacity(d);
        // Store `x` in the array.
        Array.put(x, f1, d->values);
        // Update the front index reference.
        d->front = f1;
        // Optionally expand `d`.
        expand(d)

    ///
    /// Pushes `x` to the back of `d`.
    ///
    pub def pushBack(x: a, d: MutDeque[a, r]): Unit \ { Read[r], Write[r] } =
        // Store `x` in the array.
        Array.put(x, d->back, d->values);
        // Update back index reference to point to next empty index.
        d->back = (d->back + 1) `Int32.modulo` capacity(d);
        // Optionally expand `d`.
        expand(d)

    ///
    /// Pushes the elements in `xs` to the front of `d`.
    ///
    /// The elements keep their order: the first element of `xs` becomes the front of `d`.
    ///
    pub def pushFrontAll(xs: c, d: MutDeque[a, r]): Unit \ { ForEach.Aef[c], Read[r], Write[r] } with ForEach[c] where ForEach.Elm[c] ~ a =
        let n = size(d);
        // Push the elements one at a time, which leaves them at the front in reverse order.
        foreach (x <- xs) {
            pushFront(x, d)
        };
        // Reverse the elements that were pushed.
        reverseFront(size(d) - n, d)

    ///
    /// Reverses the first `n` elements of `d` in place.
    ///
    def reverseFront(n: Int32, d: MutDeque[a, r]): Unit \ { Read[r], Write[r] } =
        let arr = d->values;
        let c = Array.length(arr);
        let f = d->front;
        def loop(i, j) = {
            if (i < j) {
                let i1 = (f + i) `Int32.modulo` c;
                let j1 = (f + j) `Int32.modulo` c;
                let x = Array.get(i1, arr);
                Array.put(Array.get(j1, arr), i1, arr);
                Array.put(x, j1, arr);
                loop(i + 1, j - 1)
            } else {
                ()
            }
        };
        loop(0, n - 1)

    ///
    /// Pushes the elements in `xs` to the back of `d`.
    ///
    /// The elements keep their order: the last element of `xs` becomes the back of `d`.
    ///
    pub def pushBackAll(xs: c, d: MutDeque[a, r]): Unit \ { ForEach.Aef[c], Read[r], Write[r] } with ForEach[c] where ForEach.Elm[c] ~ a =
        foreach (x <- xs) {
            pushBack(x, d)
        }

    ///
    /// Optionally returns the front element. Does *not* remove it.
    ///
    pub def peekFront(d: MutDeque[a, r]): Option[a] \ Read[r] =
        let f1 = d->front;
        let b1 = d->back;
        if (f1 == b1)
            None
        else
            Some(Array.get(f1, d->values))

    ///
    /// Optionally returns the back element. Does *not* remove it.
    ///
    pub def peekBack(d: MutDeque[a, r]): Option[a] \ Read[r] =
        let f1 = d->front;
        let b1 = d->back;
        if (f1 == b1)
            None
        else
            let i = (b1 - 1) `Int32.modulo` capacity(d);
            Some(Array.get(i, d->values))

    ///
    /// Doubles the capacity of `d` if the load factor is greater than or equal to `maxLoadFactor`.
    ///
    def expand(d: MutDeque[a, r]): Unit \ { Read[r], Write[r] } =
        if (shouldExpand(d)) { grow(d) }

    ///
    /// Returns `true` if the load factor is greater than or equal to `maxLoadFactor`.
    ///
    def shouldExpand(d: MutDeque[a, r]): Bool \ Read[r] =
        loadFactorOf(size(d), capacity(d)) >= maxLoadFactor()

    ///
    /// Doubles the capacity of `d`.
    ///
    def grow(d: MutDeque[a, r]): Unit \ { Read[r], Write[r] } =
        let c = capacity(d);
        // Allocate empty array `arr` with double the capacity of `a`.
        let arr = Array.empty(d->r, Int32.leftShift(c, 1));
        // Copy elements from old array `a` to empty array `arr`.
        copyElements(d->front, d->back, d->values, arr);
        // Update references.
        d->values = arr;
        d->back = computeSize(c, d->front, d->back);
        d->front = 0

    ///
    /// Compresses MutDeque `d` if the load factor is less than or equal to `minLoadFactor`.
    ///
    def compress(d: MutDeque[a, r]): Unit \ { Read[r], Write[r] } =
        if (shouldCompress(d)) { shrink(d) }

    ///
    /// Returns `true` if the load factor is less than or equal to 1 / 4.
    ///
    def shouldCompress(d: MutDeque[a, r]): Bool \ Read[r] =
        loadFactorOf(size(d), capacity(d)) <= minLoadFactor()

    ///
    /// Shrinks MutDeque `d` to half its size but never below `minCapacity`.
    ///
    def shrink(d: MutDeque[a, r]): Unit \ { Read[r], Write[r] } =
        let mc = minCapacity();
        let c = capacity(d);
        if (c > mc) {
            // Prevent the backing array from shrinking below `minCapacity`.
            // Allocate empty array `arr` with half the capacity of `a`.
            let arr = Array.empty(d->r, Int32.rightShift(c, 1));
            // Copy elements from old array `a` to empty array `arr`.
            copyElements(d->front, d->back, d->values, arr);
            // Update references.
            d->values = arr;
            d->back = computeSize(c, d->front, d->back);
            d->front = 0
        } else {
            ()
        }

    ///
    /// Copies the elements from `a` to `a1`. Mutates the array `a1`.
    ///
    def copyElements(f: Int32, b: Int32, a: Array[a, r1], a1: Array[a, r2]): Unit \ { Read[r1], Write[r2] } =
        let c = Array.length(a);
        if (f < b) {
            // If this predicate is true the elements do not "wrap around" in the array, i.e. the elements are laid out sequentially from [0 .. b].
            copyRange(f, b, a, 0, a1)
        } else {
            // Copy the front elements of `a` to a1[0 .. (c - f)].
            copyRange(f, c, a, 0, a1);
            // Copy the back  elements of `a` to a1[(c - f) .. b].
            copyRange(0, b, a, c - f, a1)
        }

    ///
    /// Copies the elements `a[start .. end]` (`end` exclusive) to `a1`, starting at index `pos` of `a1`.
    ///
    /// Elements that do not fit in `a1` are not copied.
    ///
    def copyRange(start: Int32, end: Int32, a: Array[a, r1], pos: Int32, a1: Array[a, r2]): Unit \ { Read[r1], Write[r2] } =
        let len = Int32.min(end - start, Array.length(a1) - pos);
        if (len > 0)
            Array.copyInto(srcPos = start, dstPos = pos, len = len, src = a, a1)
        else
            ()

    ///
    /// Returns the load factor, given size `s` and capacity `c`.
    ///
    def loadFactorOf(s: Int32, c: Int32): Float32 =
        Int32.toFloat32(s) / Int32.toFloat32(c)

    ///
    /// Returns the capacity of `d`.
    ///
    def capacity(d: MutDeque[a, r]): Int32 \ Read[r] =
        Array.length(d->values)

    ///
    /// Returns `true` if `MutDeque`s `a` and `b` have the same elements in the same order, i.e. are structurally equal.
    ///
    pub def sameElements(d1: MutDeque[t, r1], d2: MutDeque[t, r2]): Bool \ { Read[r1], Read[r2] } with Eq[t] = region rc3 {
        let aSize = size(d1);
        let bSize = size(d2);
        if (aSize == bSize) {
            let a1 = Array.empty(rc3, aSize);
            let b1 = Array.empty(rc3, bSize);
            copyElements(d1->front, d1->back, d1->values, a1);
            copyElements(d2->front, d2->back, d2->values, b1);
            Array.sameElements(a1, b1)
        } else
            false
    }

    ///
    /// Returns `d` as a `List`.
    ///
    pub def toList(d: MutDeque[a, r]): List[a] \ Read[r] =
        foldRight((x, acc) -> x :: acc, Nil, d)

    ///
    /// Returns `d` as an array.
    ///
    pub def toArray(rc1: Region[r1], d: MutDeque[a, r2]): Array[a, r1] \ { Read[r2], Write[r1] } =
        let len = MutDeque.capacity(d);
        let i = d->front;
        let j = d->back;
        if (i == j)
            Array#{} @ rc1
        else if (i < j)
            Array.copyOfRange(rc1, i, j, d->values)
        else {
            // The elements wrap around: copy them straight into a new array.
            let arr = Array.empty(rc1, (len - i) + j);
            copyElements(i, j, d->values, arr);
            arr
        }

    ///
    /// Returns `d` as a vector.
    ///
    pub def toVector(d: MutDeque[a, r]): Vector[a] \ Read[r] = region rc {
        let arr = Array.empty(rc, size(d));
        forEachWithIndex((i, x) -> Array.put(x, i, arr), d);
        Array.toVector(arr)
    }

    ///
    /// Returns the concatenation of the string representation
    /// of each element in `d` with `sep` inserted between each element.
    ///
    pub def join(sep: String, d: MutDeque[a, r]): String \ Read[r] with ToString[a] =
        joinWith(ToString.toString, sep, d)

    ///
    /// Returns the concatenation of the string representation
    /// of each element in `d` according to `f` with `sep` inserted between each element.
    ///
    pub def joinWith(f: a -> String \ ef, sep: String, d: MutDeque[a, r]): String \ { ef, Read[r] } = region rc {
        use StringBuilder.append;
        let lastSep = String.length(sep);
        let sb = StringBuilder.empty(rc);
        forEach(x -> { append(f(x), sb); append(sep, sb) }, d);
        StringBuilder.toString(sb) |> String.dropRight(lastSep)
    }

    ///
    /// Returns an iterator over `d`.
    ///
    /// Modifying `d` while using an iterator has undefined behavior and is dangerous.
    ///
    pub def iterator(rc: Region[r1], d: MutDeque[a, r2]): Iterator[a, { Read[r1], Write[r1], Read[r2] }, r1] \ { Write[r1], Read[r2] } =
        let i = Ref.fresh(rc, d->front);
        let next = () -> {
            let j = Ref.get(i);
            if (j == d->back) {
                None
            } else {
                let x = Array.get(j, d->values);
                Ref.put((j + 1) `Int32.modulo` capacity(d), i);
                Some(x)
            }
        };
        Iterator.unfoldWithIter(rc, next)

    ///
    /// Apply the effectful function `f` to all the elements in the MutDeque `d`.
    ///
    /// Elements that `f` pushes to `d` are not visited.
    ///
    pub def forEach(f: a -> Unit \ ef, d: MutDeque[a, r]): Unit \ { ef, Read[r] } =
        // Read the array and the indices once: a push by `f` moves the indices and may replace the array.
        let arr = d->values;
        let c = Array.length(arr);
        let b = d->back;

        def loop(i) = {
            if (i == b) {
                ()
            } else {
                f(Array.get(i, arr));
                loop((i + 1) `Int32.modulo` c)
            }
        };
        loop(d->front)

    ///
    /// Apply the effectful function `f` to all the elements in the MutDeque `d`
    /// along with that element's index.
    ///
    /// Elements that `f` pushes to `d` are not visited.
    ///
    pub def forEachWithIndex(f: (Int32, a) -> Unit \ ef, d: MutDeque[a, r]): Unit \ { ef, Read[r] } = region rc {
        let ix = Ref.fresh(rc, 0);
        forEach(x -> { let i = Ref.get(ix); f(i, x); Ref.put(i + 1, ix) }, d)
    }

    ///
    /// Shuffles a copy of `d` using the Fisher–Yates shuffle.
    ///
    pub def shuffle(rc1: Region[r1], d: MutDeque[a, r2]): MutDeque[a, r1] \ { Read[r2], Read[r1], Write[r1], Shuffle } = region rc3 {
        let arr = toArray(rc3, d) !> Array.shuffle;
        let result = empty(rc1);
        Array.forEach(x -> pushBack(x, result), arr);
        result
    }

}
