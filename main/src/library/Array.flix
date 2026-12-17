/*
 * Copyright 2019 Magnus Madsen, Stephen Tetley
 * Copyright 2024 Jonathan Lindegaard Starup
 *
 * Use of this source code is governed by the Apache 2.0 license
 * that can be found in the LICENSE.md file.
 */

instance Indexable[Array[a, r]] {
    type Idx = Int32
    type Elm = a
    type Aef = { Read[r], OutOfBounds }

    pub def get(t: Array[a, r], i: Int32): a \ { Read[r], OutOfBounds } = {
        if (0 <= i and i < Array.length(t))
            Array.get(i, t)
        else
            OutOfBounds.outOfBounds(
                "index ${i} is out of bounds for Array of length ${Array.length(t)}"
            )
    }
}

instance IndexableMut[Array[a, r]] {
    type Aef = { Write[r], OutOfBounds }

    pub def put(t: Array[a, r], i: Int32, v: a): Unit \ { Write[r], OutOfBounds } = {
        if (0 <= i and i < Array.length(t))
            Array.put(v, i, t)
        else
            OutOfBounds.outOfBounds(
                "index ${i} is out of bounds for Array of length ${Array.length(t)}"
            )
    }
}

instance Iterable[Array[a, r1]] {
    type Elm = a
    type Aef = Read[r1]

    pub def iterator(rc: Region[r2], a: Array[a, r1]): Iterator[a, { Read[r1], Read[r2], Write[r2] }, r2] \ { Read[r1], Write[r2] } =
        checked_ecast(Array.iterator(rc, a))
}

instance ForEach[Array[a, r]] {
    type Elm = a
    type Aef = Read[r]
    pub def forEach(f: a -> Unit \ ef, a: Array[a, r]): Unit \ { ef, Read[r] } = Array.forEach(f, a)
}

instance Formattable[Array[a, r]] with Formattable[a] {
    type Aef = { Formattable.Aef[a], Read[r] }

    pub def format(x: Array[a, r]): RichString \ { Formattable.Aef[a], Read[r] } =
        use RichString.{fromString, joinWith};
        fromString("Array#{") + joinWith(Formattable.format, fromString(", "), Array.toList(x)) + fromString("}")
}

///
/// Type of mutable fixed-length arrays, and its functions.
///
pub mod Array {
    use Math.Shuffle

    import java.lang.Object
    import java.lang.System

    ///
    /// Compares `a` and `b` lexicographically.
    ///
    pub def compare(a: Array[v, r1], b: Array[v, r2]): Comparison \ { Read[r1], Read[r2] } with Order[v] =
        let len = Int32.min(Array.length(a), Array.length(b));
        def loop(i) = {
            if (i < len) {
                let cmp = get(i, a) <=> get(i, b);
                if (cmp == Comparison.EqualTo)
                    loop(i + 1)
                else
                    cmp
            } else if (i < Array.length(a)) {
                Comparison.GreaterThan
            } else if (i < Array.length(b)) {
                Comparison.LessThan
            } else {
                Comparison.EqualTo
            }
        };
        loop(0)

    ///
    /// Returns a string representation of the given array `a`.
    ///
    pub def toString(a: Array[a, r]): String \ Read[r] with ToString[a] =
        "Array#{" + Array.join(", ", a) + "}"

    ///
    /// Returns a new uninitialized array of length `l` in the region `r`.
    ///
    pub def empty(rc: Region[r], l: Int32): Array[a, r] \ Write[r] =
        %%ARRAY_NEW%%(rc, Reflect.default(), l)

    ///
    /// Retrieves the value at position `i` in the array `a`.
    ///
    pub def get(i: Int32, a: Array[a, r]): a \ Read[r] =
        %%ARRAY_LOAD%%(a, i)

    ///
    /// Stores the value `x` at position `i` in the array `a`.
    ///
    pub def put(x: a, i: Int32, a: Array[a, r]): Unit \ Write[r] =
        %%ARRAY_STORE%%(a, i, x)

    ///
    /// Optionally returns the element at position `i` in the array `a`.
    ///
    pub def nth(i: Int32, a: Array[a, r]): Option[a] \ Read[r] =
        if (0 <= i and i < length(a))
            Some(get(i, a))
        else
            None

    ///
    /// Returns `true` if the given array `a` is empty.
    ///
    pub def isEmpty(a: Array[a, r]): Bool = length(a) == 0

    ///
    /// Returns `true` if the given array `a` is non-empty.
    ///
    pub def nonEmpty(a: Array[a, r]): Bool = not isEmpty(a)

    ///
    /// Returns the number of elements in the array `a`.
    ///
    pub def length(a: Array[a, r]): Int32 = %%ARRAY_LENGTH%%(a)

    ///
    /// Returns the number of elements in the array `a`.
    ///
    pub def size(a: Array[a, r]): Int32 = length(a)

    ///
    /// Returns a fresh array with the elements from the array `a` from index `start` (inclusive) until index `end` (exclusive).
    ///
    pub def slice(rc: Region[r2], start: {start = Int32}, end: {end = Int32}, a: Array[a, r1]): Array[a, r2] \ { Read[r1], Write[r2] } =
        copyOfRange(rc, start#start, end#end, a)

    ///
    /// Returns the array `a` as a list.
    ///
    pub def toList(a: Array[a, r]): List[a] \ Read[r] =
        def loop(i, acc) = {
            if (i == 0) {
                acc
            } else {
                let x = get(i - 1, a);
                loop(i - 1, x :: acc)
            }
        };
        loop(length(a), Nil)

    ///
    /// Optionally returns the array `arr` as a non-empty list.
    ///
    /// If `arr` is empty return `None`, otherwise return the Nel wrapped in `Some`.
    ///
    pub def toNel(arr: Array[a, r]): Option[Nel[a]] \ Read[r] =
        def loop(i, acc) = {
            if (i == 0) {
                acc
            } else {
                let x = get(i - 1, arr);
                loop(i - 1, Nel.cons(x, acc))
            }
        };
        if (Array.isEmpty(arr)) {
            None
        } else {
            let i = length(arr) - 1;
            Some(loop(i, Nel.singleton(get(i, arr))))
        }

    ///
    /// Returns the array `arr` as a chain.
    ///
    pub def toChain(arr: Array[a, r]): Chain[a] \ Read[r] =
        def loop(i, acc) = {
            if (i == 0) {
                acc
            } else {
                let x = get(i - 1, arr);
                loop(i - 1, Chain.cons(x, acc))
            }
        };
        loop(length(arr), Chain.empty())

    ///
    /// Optionally returns the array `arr` as a non-empty chain.
    ///
    /// If `arr` is empty return `None`, otherwise return the Nec wrapped in `Some`.
    ///
    pub def toNec(arr: Array[a, r]): Option[Nec[a]] \ Read[r] =
        def loop(i, acc) = {
            if (i == 0) {
                acc
            } else {
                let x = get(i - 1, arr);
                loop(i - 1, Nec.cons(x, acc))
            }
        };
        if (Array.isEmpty(arr)) {
            None
        } else {
            let i = length(arr) - 1;
            Some(loop(i, Nec.singleton(get(i, arr))))
        }
    ///
    /// Returns `a` as a Vector.
    ///
    pub def toVector(a: Array[a, r]): Vector[a] \ Read[r] = region rc {
        let arr1 = copyOfRange(rc, 0, length(a), a);
        unchecked_cast(arr1 as Vector[a])
    }

    ///
    /// Returns `Some(x)` if `x` is the first element of `a`.
    ///
    /// Returns `None` if `a` is empty.
    ///
    pub def head(a: Array[a, r]): Option[a] \ Read[r] =
        if (length(a) > 0) Some(get(0, a)) else None

    ///
    /// Returns `Some(x)` if `x` is the last element of `a`.
    ///
    /// Returns `None` if `a` is empty.
    ///
    pub def last(a: Array[a, r]): Option[a] \ Read[r] =
        let len = length(a);
        if (len > 0) Some(get(len - 1, a)) else None

    ///
    /// Return a new array, appending the elements `b` to elements of `a`.
    ///
    pub def append(rc3: Region[r3], a: Array[a, r1], b: Array[a, r2]): Array[a, r3] \ { Read[r1], Read[r2], Write[r3] } =
        let len1 = length(a);
        let len2 = length(b);
        if (len1 == 0)
            copyOfRange(rc3, 0, len2, b)
        else {
            let out = copyOfRange(rc3, 0, len1 + len2, a);
            updateSequence(len1, b, out);
            out
        }

    ///
    /// Returns `true` if and only if `a` contains the element `x`.
    ///
    pub def memberOf(x: a, a: Array[a, r]): Bool \ Read[r] with Eq[a] =
        exists(y -> y == x, a)

    ///
    /// Optionally finds the smallest element of `a` according to the `Order` on `a`.
    ///
    /// Returns `None` if `a` is empty.
    ///
    pub def minimum(a: Array[a, r]): Option[a] \ Read[r] with Order[a] =
        reduceLeft(Order.min, a)

    ///
    /// Optionally finds the smallest element of `a` according to the given comparator `cmp`.
    ///
    /// Returns `None` if `a` is empty.
    ///
    pub def minimumBy(cmp: (a, a) -> Comparison, a: Array[a, r]): Option[a] \ Read[r] =
        reduceLeft(Order.minBy(cmp), a)

    ///
    /// Optionally finds the largest element of `a` according to the `Order` on `a`.
    ///
    /// Returns `None` if `a` is empty.
    ///
    pub def maximum(a: Array[a, r]): Option[a] \ Read[r] with Order[a] =
        reduceLeft(Order.max, a)

    ///
    /// Optionally finds the largest element of `a` according to the given comparator `cmp`.
    ///
    /// Returns `None` if `a` is empty.
    ///
    pub def maximumBy(cmp: (a, a) -> Comparison, a: Array[a, r]): Option[a] \ Read[r] =
        reduceLeft(Order.maxBy(cmp), a)

    ///
    /// Alias for `indexOfLeft`
    ///
    pub def indexOf(x: a, a: Array[a, r]): Option[Int32] \ Read[r] with Eq[a] =
        indexOfLeft(x, a)

    ///
    /// Optionally returns the position of the first occurrence of `a` in `arr`
    /// searching from left to right.
    ///
    pub def indexOfLeft(a: a, arr: Array[a, r]): Option[Int32] \ Read[r] with Eq[a] =
        def loop(i) = {
            if (i >= length(arr))
                -1
            else if (get(i, arr) == a)
                i
            else
                loop(i + 1)
        };
        let i = loop(0);
        if (i < 0) None else Some(i)

    ///
    /// Optionally returns the position of the first occurrence of `a` in `arr`
    /// searching from right to left.
    ///
    pub def indexOfRight(a: a, arr: Array[a, r]): Option[Int32] \ Read[r] with Eq[a] =
        def loop(i) = {
            if (i < 0)
                -1
            else if (get(i, arr) == a)
                i
            else
                loop(i - 1)
        };
        let i = loop(length(arr) - 1);
        if (i < 0) None else Some(i)

    ///
    /// Return the positions of the all the occurrences of `a` in `arr`.
    ///
    pub def indicesOf(a: a, arr: Array[a, r]): Vector[Int32] \ Read[r] with Eq[a] =
        findIndices(b -> a == b, arr)

    ///
    /// Returns a range of all valid indices of the array `arr`.
    ///
    pub def indices(arr: Array[a, r]): Range[Int32] = Range.Range(0, length(arr))

    ///
    /// Alias for `findLeft`.
    ///
    pub def find(f: a -> Bool \ ef, arr: Array[a, r]): Option[a] \ { ef, Read[r] } =
        findLeft(f, arr)

    ///
    /// Optionally returns the first element of `a` that satisfies the predicate `f` when searching from left to right.
    ///
    pub def findLeft(f: a -> Bool \ ef, arr: Array[a, r]): Option[a] \ { ef, Read[r] } =
        match findIndexOfLeft(f, arr) {
            case None    => None
            case Some(i) => Some(get(i, arr))
        }

    ///
    /// Optionally returns the first element of `xs` that satisfies the predicate `f` when searching from right to left.
    ///
    pub def findRight(f: a -> Bool \ ef, arr: Array[a, r]): Option[a] \ { ef, Read[r] } =
        match findIndexOfRight(x -> f(x), arr) {
            case None    => None
            case Some(i) => Some(get(i, arr))
        }

    ///
    /// Returns an array of all integers between `b` (inclusive) and `e` (exclusive).
    ///
    /// Returns `[]` if `b >= e`.
    ///
    pub def range(rc: Region[r], b: Int32, e: Int32): Array[Int32, r] \ Write[r] =
        if (b >= e)
            Array#{} @ rc
        else {
            let f = x -> x + b;
            init(rc, f, e - b)
        }

    ///
    /// Returns an array with the element `x` repeated `n` times.
    ///
    /// Returns the empty array if `n <= 0`.
    ///
    pub def repeat(rc: Region[r], n: Int32, x: a): Array[a, r] \ Write[r] =
        if (n <= 0)
            Array#{} @ rc
        else
            %%ARRAY_NEW%%(rc, x, n)

    ///
    /// Alias for `scanLeft`.
    ///
    pub def scan(rc: Region[r], f: (b, a) -> b \ ef, s: b, arr: Array[a, r]): Array[b, r] \ { ef, Read[r], Write[r] } =
        scanLeft(rc, f, s, arr)

    ///
    /// Accumulates the result of applying `f` to `arr` going left to right.
    ///
    /// That is, the result is of the form: `[s , f(s, x1), f(f(s, x1), x2), ...]`.
    ///
    pub def scanLeft(rc: Region[r], f: (b, a) -> b \ ef, s: b, arr: Array[a, r]): Array[b, r] \ { ef, Read[r], Write[r] } =
        let len = length(arr) + 1;
        let b = repeat(rc, len, s);
        def loop(i, acc) = {
            if (i >= len)
                ()
            else {
                let s1 = f(acc, get(i - 1, arr));
                Array.put(s1, i, b);
                loop(i + 1, s1)
            }
        };
        loop(1, s);
        b

    ///
    /// Accumulates the result of applying `f` to `xs` going right to left.
    ///
    /// That is, the result is of the form: `[..., f(xn-1, f(xn, s)), f(xn, s), s]`.
    ///
    pub def scanRight(rc: Region[r], f: (a, b) -> b \ ef, s: b, a: Array[a, r]): Array[b, r] \ { ef, Read[r], Write[r] } =
        let len = length(a);
        let b = repeat(rc, len + 1, s);
        def loop(i, acc) = {
            if (i < 0)
                ()
            else {
                let s1 = f(get(i, a), acc);
                Array.put(s1, i, b);
                loop(i - 1, s1)
            }
        };
        loop(len - 1, s);
        b

    ///
    /// Returns the result of applying `f` to every element in `a`.
    ///
    pub def map(rc: Region[r2], f: a -> b \ ef, a: Array[a, r1]): Array[b, r2] \ { ef, Read[r1], Write[r2] } =
        let len = length(a);
        init(rc, i -> f(get(i, a)), len)

    ///
    /// Apply `f` to every element in array `arr`. Array `arr` is mutated.
    ///
    pub def transform(f: a -> a \ ef, arr: Array[a, r]): Unit \ { ef, Read[r], Write[r] } =
        let len = length(arr);
        def loop(i) = {
            if (i >= len)
                ()
            else {
                Array.put(f(get(i, arr)), i, arr);
                loop(i + 1)
            }
        };
        loop(0)

    ///
    /// Returns the result of applying `f` to every element in `a` along with that element's index.
    ///
    /// That is, the result is of the form: `[ f(0, a[0]), f(1, a[1]), ... ]`.
    ///
    pub def mapWithIndex(rc: Region[r2], f: (Int32, a) -> b \ ef, a: Array[a, r1]): Array[b, r2] \ { ef, Read[r1], Write[r2] } =
        let len = length(a);
        init(rc, i -> f(i, get(i, a)), len)

    ///
    /// Apply `f` to every element in array `a` along with that element's index. Array `a` is mutated.
    ///
    pub def transformWithIndex(f: (Int32, a) -> a \ ef, arr: Array[a, r]): Unit \ { ef, Read[r], Write[r] } =
        let len = length(arr);
        def loop(i) = {
            if (i >= len)
                ()
            else {
                Array.put(f(i, get(i, arr)), i, arr);
                loop(i + 1)
            }
        };
        loop(0)

    ///
    /// Returns the result of applying `f` to every element in `a` and concatenating the results.
    ///
    pub def flatMap(rc: Region[r2], f: a -> Array[b, r2] \ ef, a: Array[a, r1]): Array[b, r2] \ { ef, Read[r1], Read[r2], Write[r2] } =
        let len = length(a);
        init(rc, i -> f(get(i, a)), len) |> flatten(rc)

    ///
    /// Reverse the array `arr`, mutating it in place.
    ///
    pub def reverse(arr: Array[a, r]): Unit \ { Read[r], Write[r] } =
        let len = length(arr);
        let halflen = len / 2;
        def loop(i, j) = {
            if (i >= halflen)
                ()
            else {
                let x = get(i, arr);
                let y = get(j, arr);
                put(y, i, arr);
                put(x, j, arr);
                loop(i + 1, j - 1)
            }
        };
        loop(0, len - 1)

    ///
    /// Rotate the contents of array `arr` by `n` steps to the left.
    ///
    pub def rotateLeft(rc2: Region[r2], n: Int32, arr: Array[a, r1]): Array[a, r2] \ { Read[r1], Write[r2] } =
        let len = length(arr);
        if (len < 1)
            Array#{} @ rc2
        else if (n < 0)
            rotateRightHelper(rc2, Int32.abs(n), arr)
        else
            rotateLeftHelper(rc2, n, arr)

    ///
    /// Helper function for `rotateLeft` and `rotateRight`.
    ///
    /// Precondition: `n` must be positive.
    ///
    /// This is an explicit helper to avoid code duplication.
    ///
    def rotateLeftHelper(rc2: Region[r2], n: Int32, arr: Array[a, r1]): Array[a, r2] \ { Read[r1], Write[r2] } =
        let len = length(arr);
        let f = i -> { let i1 = n + i; get(i1 `Int32.remainder` len, arr) };
        init(rc2, f, len)

    ///
    /// Rotate the contents of array `arr` by `n` steps to the right.
    ///
    pub def rotateRight(rc2: Region[r2], n: Int32, arr: Array[a, r1]): Array[a, r2] \ { Read[r1], Write[r2] } =
        if (length(arr) < 1)
            Array#{} @ rc2
        else if (n < 0)
            rotateLeftHelper(rc2, Int32.abs(n), arr)
        else
            rotateRightHelper(rc2, n, arr)

    ///
    /// Helper function for `rotateRight` and `rotateLeft`.
    ///
    /// Precondition: `n` must be positive.
    ///
    /// This is an explicit helper to avoid code duplication.
    ///
    def rotateRightHelper(rc2: Region[r2], n: Int32, a: Array[a, r1]): Array[a, r2] \ { Read[r1], Write[r2] } =
        let len = length(a);
        let n1 = n `Int32.remainder` len;
        let start = len - n1;
        let f = i -> { let i1 = start + i; get(i1 `Int32.remainder` len, a) };
        init(rc2, f, len)

    ///
    /// Returns a copy of `a` with the element at index `i` replaced by `x`.
    ///
    /// Returns a shallow copy of `a` if `i < 0` or `i > length(xs)-1`.
    ///
    pub def update(rc: Region[r2], i: Int32, x: a, a: Array[a, r1]): Array[a, r2] \ { Read[r1], Write[r2] } =
        let len = length(a);
        let f = ix -> if (ix == i) x else get(ix, a);
        init(rc, f, len)

    ///
    /// Replace every occurrence of `src` by `dst` in the array `a`, mutating it in place.
    ///
    pub def replace(src: {src = a}, dst: {dst = a}, a: Array[a, r]): Unit \ { Read[r], Write[r] } with Eq[a] =
        transform(e -> if (e == src#src) dst#dst else e, a)

    ///
    /// Update the mutable array `b` replacing `n` elements starting at index `i` with the corresponding elements of array `a`.
    ///
    /// If any of the indices `i, i+1, i+2, ... , i+n-1` are out of range in `b` then no patching is done at these indices.
    /// If `a` becomes depleted then no further patching is done.
    /// If patching occurs at index `i+j` in `b`, then the element at index `j` in `a` is used.
    ///
    pub def patch(i: Int32, n: Int32, a: Array[a, r1], b: Array[a, r2]): Unit \ { Read[r1], Write[r2] } = region rc3 {
        let len1 = length(a);
        let size = if (n > len1) len1 else n;
        let sub = copyOfRange(rc3, 0, size, a);
        updateSequence(i, sub, b)
    }

    ///
    /// Returns `a` with `x` inserted between every two adjacent elements.
    ///
    pub def intersperse(rc: Region[r2], x: a, a: Array[a, r1]): Array[a, r2] \ { Read[r1], Write[r2] } =
        let len1 = length(a);
        let len2 = len1 + len1 - 1;
        if (len2 <= 0)
            Array#{} @ rc
        else {
            let b = repeat(rc, len2, x);
            let f = { (i, v) -> let j = i + i; Array.put(v, j, b) };
            forEachWithIndex(f, a);
            b
        }

    ///
    /// Returns the concatenation of the elements in `arrs` with the elements of `sep` inserted between every two adjacent elements.
    ///
    pub def intercalate(rc: Region[r2], sep: Array[a, r1], arrs: Array[Array[a, r1], r1]): Array[a, r2] \ { Read[r1], Read[r2], Write[r2] } =
        let count = length(arrs);
        let sepLength = length(sep);
        let sepCount = if (count < 2) 0 else count - 1;
        let len = sumLengths(arrs) + (sepCount * sepLength);
        match headArrays(arrs) {
            case None => Array#{} @ rc
            case Some(x) =>
                let out = repeat(rc, len, x);
                let overwrite = {
                    (st, a) ->
                        let (pos, i) = st;
                        if (i == 0) {
                            let pos1 = arrayWrites(0, a, out);
                            (pos1, 1)
                        } else {
                            let pos1 = arrayWrites(pos, sep, out);
                            let pos2 = arrayWrites(pos1, a, out);
                            (pos2, i + 1)
                        }
                };
                discard foldLeft(overwrite, (0, 0), arrs);
                out
        }

    ///
    /// Imperatively write `sub` at position `pos` in array `out`
    ///
    /// Return the new write position which is `pos + length(sub)`.
    ///
    /// Helper function for `intercalate` which needs to do successive writing.
    ///
    def arrayWrites(pos: Int32, sub: Array[a, r1], out: Array[a, r2]): Int32 \ { Read[r1], Write[r2] } =
        updateSequence(pos, sub, out);
        pos + length(sub)

    ///
    /// Sum the lengths of an array of arrays.
    ///
    /// Helper function for `intercalate` and `flatten`.
    ///
    def sumLengths(arrs: Array[Array[a, r1], r2]): Int32 \ Read[r2] =
        foldLeft((acc, a) -> acc + length(a), 0, arrs)

    ///
    /// Find the first non-empty array of an array of arrays (left-to-right).
    ///
    /// Helper function for `intercalate` and `flatten`.
    ///
    def headArrays(arrs: Array[Array[a, r1], r2]): Option[a] \ { Read[r1], Read[r2] } =
        let len = length(arrs);
        def loop(i) = {
            if (i >= len)
                None
            else
                match head(get(i, arrs)) {
                    case Some(x) => Some(x)
                    case None    => loop(i + 1)
                }
        };
        loop(0)

    ///
    /// Returns the transpose of `a`.
    ///
    /// Returns `a` if the dimensions of the elements of `a` are mismatched.
    ///
    pub def transpose(rc3: Region[r3], a: Array[Array[a, r1], r2]): Array[Array[a, r3], r3] \ { Read[r1], Read[r2], Write[r3] } =
        let ilen = length(a);
        if (ilen == 0)
            Array#{} @ rc3
        else {
            let jlen = length(get(0, a));
            if (jlen == 0 or uniformHelper(a, jlen))
                // Non-transposing nested copy
                init(rc3, i -> copyOfRange(rc3, 0, length(get(i, a)), get(i, a)), ilen)
            else
                init(rc3, i -> init(rc3, j -> a |> get(j) |> get(i), ilen), jlen)
        }

    ///
    /// Helper function for `transpose`.
    ///
    def uniformHelper(a: Array[Array[a, r1], r2], l: Int32): Bool \ Read[r2] =
        exists(x -> length(x) != l, a)

    ///
    /// Returns `true` if and only if `a1` is a prefix of `a2`.
    ///
    pub def isPrefixOf(a1: Array[a, r1], a2: Array[a, r2]): Bool \ { Read[r1], Read[r2] } with Eq[a] =
        let len1 = length(a1);
        if (len1 > length(a2))
            false
        else
            def loop(i) = {
                if (i >= len1)
                    true
                else if (get(i, a1) != get(i, a2))
                    false
                else
                    loop(i + 1)
            };
            loop(0)

    ///
    /// Returns `true` if and only if `a1` is an infix of `a2`.
    ///
    pub def isInfixOf(a1: Array[a, r1], a2: Array[a, r2]): Bool \ { Read[r1], Read[r2] } with Eq[a] =
        let len1 = length(a1);
        let len2 = length(a2);
        if (len1 > len2)
            false
        else if (len1 == 0)
            true
        else
            isInfixOfSearch(a1, a2, len1, len2, 0)

    ///
    /// Helper function for `isInfixOf` - scan a2 to find a match with first element of a1.
    ///
    /// Precondition: len1 (length of a1) > 0
    ///
    def isInfixOfSearch(a1: Array[a, r1], a2: Array[a, r2], len1: Int32, len2: Int32, j: Int32): Bool \ { Read[r1], Read[r2] } with Eq[a] =
        if (j >= len2)
            false
        else if (get(0, a1) == get(j, a2))
            isInfixOfCheck(a1, a2, len1, len2, 1, j + 1)
        else
            isInfixOfSearch(a1, a2, len1, len2, j + 1)

    ///
    /// Helper function for `isInfixOf` - a1 has started matching, scan to see if it all matches.
    ///
    def isInfixOfCheck(a1: Array[a, r1], a2: Array[a, r2], len1: Int32, len2: Int32, i: Int32, j: Int32): Bool \ { Read[r1], Read[r2] } with Eq[a] =
        if (i >= len1)
            // a1 exhausted, so success
            true
        else if (j >= len2)
            // a2 exhausted, a1 still trying to match, so failure
            false
        else if (get(i, a1) == get(j, a2))
            isInfixOfCheck(a1, a2, len1, len2, i + 1, j + 1)
        else
            isInfixOfSearch(a1, a2, len1, len2, j + 1)

    ///
    /// Returns `true` if and only if `a1` is a suffix of `a2`.
    ///
    pub def isSuffixOf(a1: Array[a, r1], a2: Array[a, r2]): Bool \ { Read[r1], Read[r2] } with Eq[a] =
        let len1 = length(a1);
        let len2 = length(a2);
        if (len1 > len2)
            false
        else
            def loop(i, j) = {
                if (i < 0)
                    true
                else if (get(i, a1) != get(j, a2))
                    false
                else
                    loop(i - 1, j - 1)
            };
            loop(len1 - 1, len2 - 1)

    ///
    /// Returns the result of applying `combine` to all the elements in `a`, using `empty` as the initial value.
    ///
    pub def fold(arr: Array[a, r]): a \ Read[r] with Monoid[a] = foldLeft(Monoid.combine, Monoid.empty(), arr)

    ///
    /// Applies `f` to a start value `s` and all elements in `a` going from left to right.
    ///
    /// That is, the result is of the form: `f(...f(f(s, a[0]), a[1])..., xn)`.
    ///
    pub def foldLeft(f: (b, a) -> b \ ef, s: b, arr: Array[a, r]): b \ { ef, Read[r] } =
        let len = length(arr);
        def loop(i, acc) = {
            if (i >= len)
                acc
            else
                loop(i + 1, f(acc, get(i, arr)))
        };
        loop(0, s)

    ///
    /// Applies `f` to a start value `s` and all elements in `a` going from right to left.
    ///
    /// That is, the result is of the form: `f(a[0], ...f(a[n-1], f(a[n], s))...)`.
    ///
    pub def foldRight(f: (a, b) -> b \ ef, s: b, arr: Array[a, r]): b \ { ef, Read[r] } =
        def loop(i, acc) = {
            if (i < 0)
                acc
            else
                loop(i - 1, f(get(i, arr), acc))
        };
        loop(length(arr) - 1, s)

    ///
    /// Returns the result of mapping each element and combining the results.
    ///
    pub def foldMap(f: a -> b \ ef, arr: Array[a, r]): b \ { ef, Read[r] } with Monoid[b] =
        foldLeft((acc, x) -> Monoid.combine(acc, f(x)), Monoid.empty(), arr)

    ///
    /// Applies `f` to all elements in `a` going from left to right until a single value `v` is obtained. Returns `Some(v)`.
    ///
    /// Returns `None` if `a` is empty.
    ///
    pub def reduceLeft(f: (a, a) -> a \ ef, a: Array[a, r]): Option[a] \ { ef, Read[r] } =
        let len = length(a);
        def loop(i, acc) = {
            if (i >= len)
                acc
            else
                loop(i + 1, f(acc, get(i, a)))
        };
        if (len == 0)
            None
        else
            Some(loop(1, get(0, a)))

    ///
    /// Applies `f` to all elements in `arr` going from right to left until a single value `v` is obtained. Returns `Some(v)`.
    ///
    /// Returns `None` if `arr` is empty.
    ///
    pub def reduceRight(f: (a, a) -> a \ ef, arr: Array[a, r]): Option[a] \ { ef, Read[r] } =
        let len = length(arr);
        def loop(i, acc) = {
            if (i < 0)
                acc
            else
                loop(i - 1, f(get(i, arr), acc))
        };
        if (len == 0)
            None
        else
            Some(loop(len - 2, get(len - 1, arr)))

    ///
    /// Returns the number of elements in `a` that satisfy the predicate `f`.
    ///
    pub def count(f: a -> Bool \ ef, a: Array[a, r]): Int32 \ { ef, Read[r] } =
        foldLeft((b, x) -> if (f(x)) b + 1 else b, 0, a)

    ///
    /// Returns the sum of all elements in the array `a`.
    ///
    pub def sum(a: Array[Int32, r]): Int32 \ Read[r] =
        foldLeft((+), 0, a)

    ///
    /// Returns the sum of all elements in the array `a` according to the function `f`.
    ///
    pub def sumWith(f: a -> Int32 \ ef, a: Array[a, r]): Int32 \ { ef, Read[r] } =
        foldLeft((acc, x) -> acc + f(x), 0, a)

    ///
    /// Returns the concatenation of the arrays of in the array `arrs`.
    ///
    pub def flatten(rc: Region[r2], arrs: Array[Array[a, r1], r1]): Array[a, r2] \ { Read[r1], Read[r2], Write[r2] } =
        let len = sumLengths(arrs);
        match headArrays(arrs) {
            case None => Array#{} @ rc
            case Some(x) => {
                let out = repeat(rc, len, x);
                discard foldLeft((pos, a) -> arrayWrites(pos, a, out), 0, arrs);
                out
            }
        }

    ///
    /// Returns `true` if and only if at least one element in `arr` satisfies the predicate `f`.
    ///
    /// Returns `false` if `arr` is empty.
    ///
    pub def exists(f: a -> Bool \ ef, arr: Array[a, r]): Bool \ { ef, Read[r] } =
        let len = length(arr);
        def loop(i) = {
            if (i >= len)
                false
            else if (f(get(i, arr)))
                true
            else
                loop(i + 1)
        };
        loop(0)

    ///
    /// Returns `true` if and only if all elements in `arr` satisfy the predicate `f`.
    ///
    /// Returns `true` if `arr` is empty.
    ///
    pub def forAll(f: a -> Bool \ ef, arr: Array[a, r]): Bool \ { ef, Read[r] } =
        let len = length(arr);
        def loop(i) = {
            if (i >= len)
                true
            else if (f(get(i, arr)))
                loop(i + 1)
            else
                false
        };
        loop(0)

    ///
    /// Returns an array of every element in `arr` that satisfies the predicate `f`.
    ///
    pub def filter(rc: Region[r2], f: a -> Bool \ ef, arr: Array[a, r1]): Array[a, r2] \ { ef, Read[r1], Read[r2], Write[r2] } =
        let len = length(arr);
        if (len < 1) {
            Array#{} @ rc
        } else {
            let out = empty(rc, len);
            def loop(i, j) = {
                if (i >= len)
                    j
                else {
                    let x = get(i, arr);
                    if (f(x)) {
                        Array.put(x, j, out);
                        loop(i + 1, j + 1)
                    } else {
                        loop(i + 1, j)
                    }
                }
            };
            let endPos = loop(0, 0);
            copyOfRange(rc, 0, endPos, out)
        }

    ///
    /// Returns a pair of arrays `(a1, a2)`.
    ///
    /// `a1` contains all elements of `a` that satisfy the predicate `f`.
    /// `a2` contains all elements of `a` that do not satisfy the predicate `f`.
    ///
    pub def partition(rc2: Region[r2], rc3: Region[r3], f: a -> Bool \ ef, a: Array[a, r1]): (Array[a, r2], Array[a, r3]) \ { ef, Read[r1], Write[r2], Write[r3] } =
        def step(acc, x) = {
            let (k1, k2) = acc;
            if (f(x)) (ks -> k1(x :: ks), k2) else (k1, ks -> k2(x :: ks))
        };
        let (fx, fy) = foldLeft(step, (identity, identity), a);
        (List.toArray(rc2, fx(Nil)), List.toArray(rc3, fy(Nil)))

    ///
    /// Returns a pair of arrays `(a1, a2)`.
    ///
    /// `a1` is the longest prefix of `a` that satisfies the predicate `f`.
    /// `a2` is the remainder of `a`.
    ///
    pub def span(rc2: Region[r2], rc3: Region[r3], f: a -> Bool \ ef, a: Array[a, r1]): (Array[a, r2], Array[a, r3]) \ { ef, Read[r1], Write[r2], Write[r3] } =
        match findIndexOfLeft(x -> not (f(x)), a) {
            case None    => (takeLeft(rc2, length(a), a), Array#{} @ rc3)
            case Some(i) => (takeLeft(rc2, i, a), dropLeft(rc3, i, a))
        }

    ///
    /// Alias for `dropLeft`.
    ///
    pub def drop(rc: Region[r2], n: Int32, a: Array[a, r1]): Array[a, r2] \ { Read[r1], Write[r2] } =
        dropLeft(rc, n, a)

    ///
    /// Returns a copy of array `a`, dropping the first `n` elements.
    ///
    /// Returns `[]` if `n > length(a)`.
    ///
    pub def dropLeft(rc: Region[r2], n: Int32, a: Array[a, r1]): Array[a, r2] \ { Read[r1], Write[r2] } =
        let len = length(a);
        if (n > len)
            Array#{} @ rc
        else {
            let start = if (n < 0) 0 else n;
            copyOfRange(rc, start, len, a)
        }

    ///
    /// Returns a copy of array `a`, dropping the last `n` elements.
    ///
    /// Returns `[]` if `n > length(a)`.
    ///
    pub def dropRight(rc: Region[r2], n: Int32, a: Array[a, r1]): Array[a, r2] \ { Read[r1], Write[r2] } =
        let len = length(a);
        if (n >= len)
            Array#{} @ rc
        else {
            let end = if (n < 0) len else len - n;
            copyOfRange(rc, 0, end, a)
        }

    ///
    /// Alias for `dropWhileLeft`.
    ///
    pub def dropWhile(rc: Region[r2], f: a -> Bool \ ef, a: Array[a, r1]): Array[a, r2] \ { ef, Read[r1], Write[r2] } =
        dropWhileLeft(rc, f, a)

    ///
    /// Returns copy of array `a` without the longest prefix that satisfies the predicate `f`.
    ///
    pub def dropWhileLeft(rc: Region[r2], f: a -> Bool \ ef, a: Array[a, r1]): Array[a, r2] \ { ef, Read[r1], Write[r2] } =
        match findIndexOfLeft(x -> not (f(x)), a) {
            case None    => Array#{} @ rc
            case Some(i) => dropLeft(rc, i, a)
        }

    ///
    /// Returns copy of array `a` without the longest suffix that satisfies the predicate `f`.
    ///
    pub def dropWhileRight(rc: Region[r2], f: a -> Bool \ ef, a: Array[a, r1]): Array[a, r2] \ { ef, Read[r1], Write[r2] } =
        match findIndexOfRight(x -> not (f(x)), a) {
            case None    => Array#{} @ rc
            case Some(i) => copyOfRange(rc, 0, i + 1, a)
        }

    ///
    /// Alias for `takeLeft`.
    ///
    pub def take(rc: Region[r2], n: Int32, a: Array[a, r1]): Array[a, r2] \ { Read[r1], Write[r2] } =
        takeLeft(rc, n, a)

    ///
    /// Returns a fresh array taking first `n` elements of `a`.
    ///
    /// Returns `a` if `n > length(xs)`.
    ///
    pub def takeLeft(rc: Region[r2], n: Int32, a: Array[a, r1]): Array[a, r2] \ { Read[r1], Write[r2] } =
        if (n <= 0)
            Array#{} @ rc
        else {
            let len = length(a);
            let end = if (n > len) len else n;
            copyOfRange(rc, 0, end, a)
        }

    ///
    /// Returns a fresh array taking last `n` elements of `a`.
    ///
    /// Returns `a` if `n > length(xs)`.
    ///
    pub def takeRight(rc: Region[r2], n: Int32, a: Array[a, r1]): Array[a, r2] \ { Read[r1], Write[r2] } =
        if (n <= 0)
            Array#{} @ rc
        else {
            let len = length(a);
            let start = if (n > len) 0 else len - n;
            copyOfRange(rc, start, len, a)
        }

    ///
    /// Alias for `takeWhileLeft`.
    ///
    pub def takeWhile(rc: Region[r2], f: a -> Bool \ ef, a: Array[a, r1]): Array[a, r2] \ { ef, Read[r1], Write[r2] } =
        takeWhileLeft(rc, f, a)

    ///
    /// Returns the longest prefix of `a` that satisfies the predicate `f`.
    ///
    pub def takeWhileLeft(rc: Region[r2], f: a -> Bool \ ef, a: Array[a, r1]): Array[a, r2] \ { ef, Read[r1], Write[r2] } =
        match findIndexOfLeft(x -> not (f(x)), a) {
            case None    => copyOfRange(rc, 0, length(a), a)
            case Some(i) => takeLeft(rc, i, a)
        }

    ///
    /// Returns the longest suffix of `a` that satisfies the predicate `f`.
    ///
    pub def takeWhileRight(rc: Region[r2], f: a -> Bool \ ef, a: Array[a, r1]): Array[a, r2] \ { ef, Read[r1], Write[r2] } =
        match findIndexOfRight(x -> not (f(x)), a) {
            case None    => copyOfRange(rc, 0, length(a), a)
            case Some(i) => copyOfRange(rc, i + 1, length(a), a)
        }

    ///
    /// Partitions `a` into subarrays such that for any two elements `x` and `y` in a subarray, `f(x, y)` is true.
    ///
    /// A subarray is created by iterating through the remaining elements of `a` from left to right and adding an
    /// element to the subarray if and only if doing so creates no conflicts with the elements already in the subarray.
    ///
    /// The function `f` must be pure and define an equivalence relation.
    ///
    pub def groupWith(rc1: Region[r1], f: (a, a) -> Bool, a: Array[a, r2]): Array[Array[a, r1], r1] \ { Read[r2], Write[r1] } =
        let xs = toList(a);
        groupByHelper(rc1, f, xs, Nil) |> List.toArray(rc1)

    ///
    /// Partitions `a` into subarrays such that for any two elements `x` and `y` in a subarray,
    /// if `f(x)` and `f(y)` are equal according to `Eq` on `b`.
    ///
    /// A subarray is created by iterating through the remaining elements of `a` from left to right and adding an
    /// element to the subarray if and only if doing so creates no conflicts with the elements already in the subarray.
    ///
    pub def groupBy(rc1: Region[r2], f: a -> b, a: Array[a, r1]): Array[Array[a, r2], r2] \ { Read[r1], Write[r2] } with Eq[b] =
        groupWith(rc1, Eq.eq `on` f, a)

    ///
    /// Helper function for `groupWith`.
    ///
    def groupByHelper(rc: Region[r], f: (a, a) -> Bool, xs: List[a], ac: List[Array[a, r]]): List[Array[a, r]] \ Write[r] = match xs {
        case Nil => List.reverse(ac)
        case x :: rs =>
            let (rc1, rc2) = extractHelper(rc, f, rs, Nel.singleton(x), Nil);
            groupByHelper(rc, f, rc2, rc1 :: ac)
    }

    ///
    /// Helper function for `groupWith`.
    ///
    def extractHelper(rc: Region[r], f: (a, a) -> Bool, xs: List[a], ps: Nel[a], ns: List[a]): (Array[a, r], List[a]) \ Write[r] = match xs {
        case Nil => {
            let a = Nel.reverse(ps);
            (Nel.toArray(rc, a), List.reverse(ns))
        }
        case x :: rs =>
            if (f(x, Nel.head(ps)))
                extractHelper(rc, f, rs, Nel.cons(x, ps), ns)
            else
                extractHelper(rc, f, rs, ps, x :: ns)
    }

    ///
    /// Returns an array where the element at index `i` is `(x, y)` where
    /// `x` is the element at index `i` in `a` and `y` is the element at index `i` in `b`.
    ///
    /// If either `a` or `b` becomes depleted, then no further elements are added to the resulting array.
    ///
    pub def zip(rc3: Region[r3], a: Array[a, r1], b: Array[b, r2]): Array[(a, b), r3] \ { Read[r1], Read[r2], Write[r3] } =
        let len = Int32.min(length(a), length(b));
        init(rc3, i -> (get(i, a), get(i, b)), len)

    ///
    /// Returns an array where the element at index `i` is `f(x, y)` where
    /// `x` is the element at index `i` in `a` and `y` is the element at index `i` in `b`.
    ///
    /// If either `a` or `b` becomes depleted, then no further elements are added to the resulting array.
    ///
    pub def zipWith(rc3: Region[r3], f: (a, b) -> c \ ef, a: Array[a, r1], b: Array[b, r2]): Array[c, r3] \ { ef, Read[r1], Read[r2], Write[r3] } =
        let len = Int32.min(length(a), length(b));
        init(rc3, i -> f(get(i, a), get(i, b)), len)

    ///
    /// Returns a pair of arrays, the first containing all first components in `a`
    /// and the second containing all second components in `a`.
    ///
    pub def unzip(rc1: Region[r1], rc2: Region[r2], a: Array[(a, b), r3]): (Array[a, r1], Array[b, r2]) \ { Write[r1], Write[r2], Read[r3] } =
        let len = length(a);
        if (len <= 0)
            (Array#{} @ rc1, Array#{} @ rc2)
        else {
            let (x, y) = get(0, a);
            let arr = repeat(rc1, len, x);
            let brr = repeat(rc2, len, y);
            def loop(i) = {
                if (i < len) {
                    let (l, r) = get(i, a);
                    Array.put(l, i, arr);
                    Array.put(r, i, brr);
                    loop(i + 1)
                } else
                    ()
            };
            loop(1);
            (arr, brr)
        }

    ///
    /// Alias for `foldLeft2`.
    ///
    pub def fold2(f: (c, a, b) -> c \ ef, c: c, a: Array[a, r1], b: Array[b, r2]): c \ { ef, Read[r1], Read[r2] } =
        foldLeft2(f, c, a, b)

    ///
    /// Accumulates the result of applying `f` pairwise to the elements of `a` and `b`
    /// starting with the initial value `c` and going from left to right.
    ///
    pub def foldLeft2(f: (c, a, b) -> c \ ef, c: c, a: Array[a, r1], b: Array[b, r2]): c \ { ef, Read[r1], Read[r2] } =
        let lena = length(a);
        let lenb = length(b);
        def loop(i, acc) = {
            if (i >= lena or i >= lenb)
                acc
            else
                loop(i + 1, f(acc, get(i, a), get(i, b)))
        };
        loop(0, c)

    ///
    /// Accumulates the result of applying `f` pairwise to the elements of `a` and `b`
    /// starting with the initial value `c` and going from right to left.
    ///
    pub def foldRight2(f: (a, b, c) -> c \ ef, c: c, a: Array[a, r1], b: Array[b, r2]): c \ { ef, Read[r1], Read[r2] } =
        def loop(i, j, acc) = {
            if (i < 0 or j < 0)
                acc
            else
                loop(i - 1, j - 1, f(get(i, a), get(j, b), acc))
        };
        let starta = length(a) - 1;
        let startb = length(b) - 1;
        loop(starta, startb, c)

    ///
    /// Collects the results of applying the partial function `f` to every element in `a`.
    ///
    pub def filterMap(rc: Region[r2], f: a -> Option[b] \ ef, a: Array[a, r1]): Array[b, r2] \ { ef, Read[r1], Write[r2] } =
        foldLeft(
            (k, x) -> match f(x) {
                case None    => k
                case Some(b) => ks -> k(b :: ks)
            },
            identity,
            a
        )
            |> k -> k(Nil)
            |> List.toArray(rc)

    ///
    /// Alias for `findMapLeft`.
    ///
    pub def findMap(f: a -> Option[b] \ ef, a: Array[a, r]): Option[b] \ { ef, Read[r] } = findMapLeft(f, a)

    ///
    /// Returns the first non-None result of applying the partial function `f` to each element of `a`
    /// going from left to right.
    ///
    /// Returns `None` if every element of `a` produces `None`.
    ///
    pub def findMapLeft(f: a -> Option[b] \ ef, a: Array[a, r]): Option[b] \ { ef, Read[r] } =
        let len = length(a);
        def loop(i) = {
            if (i >= len)
                None
            else
                let x = f(get(i, a));
                match x {
                    case Some(v) => Some(v)
                    case None    => loop(i + 1)
                }
        };
        loop(0)

    ///
    /// Returns the first non-None result of applying the partial function `f` to each element of `a`
    /// going from right to left.
    ///
    /// Returns `None` if every element of `a` produces `None`.
    ///
    pub def findMapRight(f: a -> Option[b] \ ef, a: Array[a, r]): Option[b] \ { ef, Read[r] } =
        let len = length(a);
        def loop(i) = {
            if (i < 0)
                None
            else
                let x = f(get(i, a));
                match x {
                    case Some(v) => Some(v)
                    case None    => loop(i - 1)
                }
        };
        loop(len - 1)

    ///
    /// Returns the array `a` as a set.
    ///
    pub def toSet(a: Array[a, r]): Set[a] \ Read[r] with Order[a] =
        foldRight(Set.insert, Set.empty(), a)

    ///
    /// Returns the association list `xs` as a map.
    ///
    /// If `xs` contains multiple mappings with the same key, `toMap` does not
    /// make any guarantees about which mapping will be in the resulting map.
    ///
    pub def toMap(a: Array[(a, b), r]): Map[a, b] \ Read[r] with Order[a] =
        foldRight((x, m) -> Map.insert(fst(x), snd(x), m), Map.empty(), a)

    ///
    /// Alias for `findIndexOfLeft`.
    ///
    pub def findIndexOf(f: a -> Bool \ ef, a: Array[a, r]): Option[Int32] \ { ef, Read[r] } =
        findIndexOfLeft(f, a)

    ///
    /// Optionally returns the position of the first element in `x` satisfying `f`.
    ///
    pub def findIndexOfLeft(f: a -> Bool \ ef, a: Array[a, r]): Option[Int32] \ { ef, Read[r] } =
        let len = length(a);
        if (len < 1)
            None
        else {
            def loop(i) = {
                if (i >= len)
                    -1
                else if (f(get(i, a)))
                    i
                else
                    loop(i + 1)
            };
            let i = loop(0);
            if (i < 0) None else Some(i)
        }

    ///
    /// Optionally returns the position of the first element in `a` satisfying `f`
    /// searching from right to left.
    ///
    pub def findIndexOfRight(f: a -> Bool \ ef, a: Array[a, r]): Option[Int32] \ { ef, Read[r] } =
        let len = length(a);
        def loop(i) = {
            if (i < 0)
                -1
            else if (f(get(i, a)))
                i
            else
                loop(i - 1)
        };
        let i = loop(len - 1);
        if (i < 0) None else Some(i)

    ///
    /// Returns the positions of the all the elements in `a` satisfying `f`.
    ///
    pub def findIndices(f: a -> Bool \ ef, a: Array[a, r]): Vector[Int32] \ { ef, Read[r] } = region rc {
        let len = length(a);
        let l = MutList.empty(rc);
        def loop(i) = {
            if (i >= len)
                ()
            else {
                if (f(get(i, a))) { MutList.push(i, l) };
                loop(i + 1)
            }
        };
        loop(0);
        MutList.toVector(l)
    }

    ///
    /// Build an array of length `len` by applying `f` to the successive indices.
    ///
    pub def init(rc: Region[r], f: Int32 -> a \ ef, len: Int32): Array[a, r] \ { ef, Write[r] } =
        if (len <= 0)
            Array#{} @ rc
        else {
            let x = f(0);
            let a = Array.repeat(rc, len, x);
            def loop(i) = {
                if (i < len) {
                    Array.put(f(i), i, a);
                    loop(i + 1)
                } else
                    ()
            };
            loop(1);
            a
        }

    ///
    /// Returns `true` if arrays `a` and `b` have the same elements in the same order, i.e. are structurally equal.
    ///
    pub def sameElements(a: Array[a, r1], b: Array[a, r2]): Bool \ { Read[r1], Read[r2] } with Eq[a] =
        let alen = length(a);
        let blen = length(b);
        def loop(i) = {
            if (i >= alen)
                true
            else if (get(i, a) != get(i, b))
                false
            else
                loop(i + 1)
        };
        if (alen == blen)
            loop(0)
        else
            false

    ///
    /// Returns an iterator over `a`
    ///
    /// Modifying `a` while using an iterator has undefined behavior and is dangerous.
    ///
    pub def iterator(rc: Region[r1], a: Array[a, r2]): Iterator[a, { Read[r1], Write[r1], Read[r2] }, r1] \ Write[r1] =
        Iterator.range(rc, 0, length(a)) |> Iterator.map(i -> Array.get(i, a))

    ///
    /// Apply the effectful function `f` to all the elements in the array `a`.
    ///
    pub def forEach(f: a -> Unit \ ef, a: Array[a, r]): Unit \ { ef, Read[r] } =
        let len = length(a);
        def loop(i) = {
            if (i >= len)
                ()
            else {
                f(get(i, a));
                loop(i + 1)
            }
        };
        loop(0)

    ///
    /// Apply the effectful function `f` to all the elements in the array `a`.
    ///
    pub def forEachWithIndex(f: (Int32, a) -> Unit \ ef, a: Array[a, r]): Unit \ { ef, Read[r] } =
        let len = length(a);
        def loop(i) = {
            if (i >= len)
                ()
            else {
                f(i, get(i, a));
                loop(i + 1)
            }
        };
        loop(0)

    ///
    /// Update the mutable array `a` with the elements starting at index `i` replaced by `sub`.
    ///
    pub def updateSequence(i: Int32, sub: Array[a, r1], a: Array[a, r2]): Unit \ { Read[r1], Write[r2] } =
        // The indices of `a` that `sub` covers. The elements of `a` are written, but never read.
        let begin = Int32.max(i, 0);
        let end = Int32.min(i + length(sub), length(a));
        def loop(ix) = {
            if (ix >= end)
                ()
            else {
                Array.put(get(ix - i, sub), ix, a);
                loop(ix + 1)
            }
        };
        loop(begin)

    ///
    /// Returns the concatenation of the string representation
    /// of each element in `a` with `sep` inserted between each element.
    ///
    pub def join(sep: String, a: Array[a, r]): String \ Read[r] with ToString[a] =
        joinWith(ToString.toString, sep, a)

    ///
    /// Returns the concatenation of the string representation
    /// of each element in `a` according to `f` with `sep` inserted between each element.
    ///
    pub def joinWith(f: a -> String \ ef, sep: String, a: Array[a, r]): String \ { ef, Read[r] } = region rc {
        use StringBuilder.append;
        let lastSep = String.length(sep);
        let sb = StringBuilder.empty(rc);
        forEach(x -> { append(f(x), sb); append(sep, sb) }, a);
        StringBuilder.toString(sb) |> String.dropRight(lastSep)
    }

    ///
    /// Sort array `a` so that elements are ordered from low to high according to their `Order` instance.
    /// The array is mutated in-place.
    ///
    /// The sort is not stable, i.e., equal elements may appear in a different order than in the input `a`.
    ///
    /// The sort implementation is a Quicksort.
    ///
    pub def sort(a: Array[a, r]): Unit \ { Read[r], Write[r] } with Order[a] =
        sortWith(Order.compare, a)

    ///
    /// Sort array `a` so that elements are ordered from low to high according to the `Order` instance for
    /// the values obtained by applying `f` to each element. The array is mutated in-place.
    ///
    /// The sort is not stable, i.e., equal elements may appear in a different order than in the input `a`.
    ///
    /// The sort implementation is a Quicksort.
    ///
    pub def sortBy(f: a -> b, a: Array[a, r]): Unit \ { Read[r], Write[r] } with Order[b] =
        sortWith(Order.compare `on` f, a)

    ///
    /// Sort array `a` so that elements are ordered from low to high according to the comparison function `cmp`.
    /// The array is mutated in-place.
    ///
    /// The sort is not stable, i.e., equal elements may appear in a different order than in the input `a`.
    ///
    /// The sort implementation is a Quicksort.
    ///
    pub def sortWith(cmp: (a, a) -> Comparison, a: Array[a, r]): Unit \ { Read[r], Write[r] } =
        sortWithin(cmp, 0, length(a) - 1, a)

    ///
    /// Sort array `a` between the indices `lo` and `hi` (both inclusive) so that elements in that range are ordered
    /// from low to high according to the comparison function `cmp`. The array is mutated in-place where elements
    /// outside the specified range are not changed. If `lo >= hi`, this does nothing.
    ///
    /// The sort is not stable, i.e., equal elements may appear in a different order than in the input `a`.
    ///
    /// The sort implementation is a Quicksort.
    ///
    pub def sortWithin(cmp: (a, a) -> Comparison, lo: Int32, hi: Int32, a: Array[a, r]): Unit \ { Read[r], Write[r] } =
        if (lo >= hi)
            ()
        else {
            let p = quicksortPartition(cmp, a, lo, hi);
            sortWithin(cmp, lo, p - 1, a);
            sortWithin(cmp, p + 1, hi, a)
        }

    ///
    /// Swap the elements at `i` and `j` (helper for sorting).
    ///
    /// Precondition: `i` and `j` are within bounds.
    ///
    pub def swap(i: Int32, j: Int32, a: Array[a, r]): Unit \ { Read[r], Write[r] } =
        let x = get(i, a);
        let y = get(j, a);
        Array.put(y, i, a);
        Array.put(x, j, a)

    ///
    /// Partition step of the Quicksort algorithm.
    ///
    def quicksortPartition(cmp: (a, a) -> Comparison, a: Array[a, r], lo: Int32, hi: Int32): Int32 \ { Read[r], Write[r] } =
        let pivot = get(hi, a);
        let i = forWithAccum(
            lo,
            hi - 1,
            lo,
            (j, ix) ->
                if (cmp(get(j, a), pivot) == Comparison.LessThan) {
                    swap(ix, j, a);
                    ix + 1
                } else
                    ix
        );
        swap(i, hi, a);
        i

    ///
    /// A for loop with an accumulator (helper for sorting).
    ///
    /// precondition: lo <= hi
    ///
    def forWithAccum(lo: Int32, hi: Int32, ac: a, f: (Int32, a) -> a \ ef): a \ ef =
        if (lo > hi)
            ac
        else if (lo == hi)
            f(lo, ac)
        else {
            let ac1 = f(lo, ac);
            forWithAccum(lo + 1, hi, ac1, f)
        }

    ///
    /// Perform a binary search for `x` on the sorted array `a` and returns the position of `x`.
    ///
    /// Returns `None` if `a` does not contain `x`. Otherwise returns `Some(i)`,
    /// where `Array.get(i, a) == x`.
    ///
    /// Assumes `a` is sorted. If this is not the case the result is undefined.
    ///
    /// If `a` contains multiple `x`-values then the index of one of them will be returned.
    ///
    pub def binarySearch(x: a, a: Array[a, r]): Option[Int32] \ Read[r] with Order[a] =
        def f(lo, hi) = {
            if (lo <= hi) {
                let mid = (lo + hi) `Int32.rightShift` 1; // Shifting by 1 is slightly faster than dividing by 2.
                match get(mid, a) <=> x {
                    case Comparison.LessThan    => f(mid + 1, hi)
                    case Comparison.GreaterThan => f(lo, mid - 1)
                    case Comparison.EqualTo     => Some(mid)
                }
            } else
                None
        };
        let len = length(a);
        f(0, len - 1)

    ///
    /// Copies the range between `srcPos` (inclusive) to `srcPos + len` (exclusive) of `src` into `dst` starting from `dstPos` (inclusive).
    /// A valid range has the following properties:
    ///   0 <= len.
    ///   0 <= `srcPos`.
    ///   0 <= `dstPos`.
    ///   `srcPos + len` <= `length(src)`.
    ///   `dstPos + len` <= `length(dst)`.
    ///
    /// If `src` and `dst` refer to the same array the result will be as though the range was copied to a separate array before pasting to the `dst` array.
    pub def copyInto(srcPos: {srcPos = Int32}, dstPos: {dstPos = Int32}, len: {len = Int32}, src: {src = Array[a, r1]}, dst: Array[a, r2]): Unit \ { Read[r1], Write[r2] } =
        let srcObj: Object = checked_cast(src#src);
        let dstObj: Object = checked_cast(dst);
        unsafe IO as { Read[r1], Write[r2] } { System.arraycopy(srcObj, srcPos#srcPos, dstObj, dstPos#dstPos, len#len) }

    ///
    /// Returns a shallow copy of the array `a`.
    ///
    pub def copy(rc: Region[r2], a: Array[a, r1]): Array[a, r2] \ { Read[r1], Write[r2] } =
        copyOfRange(rc, 0, length(a), a)

    ///
    /// Copies the range between `b` (inclusive) and `e` (exclusive) of a into an empty array.
    ///
    /// A valid range has the following properties:
    ///   - 0 <= `b` <= `length(a)`.
    ///   - `e` >= `b`.
    /// If the range is valid and greater than the length of `a`, the resulting array will have the length of the range
    /// and include the specified range of `a`.
    ///
    pub def copyOfRange(rc: Region[r2], b: Int32, e: Int32, a: Array[a, r1]): Array[a, r2] \ { Read[r1], Write[r2] } =
        %%ARRAY_SLICE%%(rc, a, b, e)

    ///
    /// Shuffles `a` using a random permutation.
    ///
    pub def shuffle(a: Array[a, r]): Unit \ { Read[r], Write[r], Shuffle } = {
        let len = Array.length(a);

        // Compute a random permutation.
        let perm = Shuffle.permutation(len);

        // Apply the permutation: result[i] = a[perm[i]].
        let result = Vector.init(i -> Array.get(Vector.get(i, perm), a), len);

        // Write the result back into a.
        Vector.forEachWithIndex((i, v) -> Array.put(v, i, a), result)
    }

}
