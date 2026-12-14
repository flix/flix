/*
 *  Copyright 2025 Ry Wiese
 *
 * Use of this source code is governed by the Apache 2.0 license
 * that can be found in the LICENSE.md file.
 */

///
/// Trait for types that support iterating over their elements with `forEach`, and its functions.
///
pub mod ForEach {

    ///
    /// Trait for types that support iterating over their elements with `forEach`.
    ///
    /// A `foreach` loop calls `forEach`, and so does every function that takes a `ForEach` argument.
    ///
    /// The elements are visited in the order of the collection's `toList`.
    ///
    /// A map is visited as `(key, value)` pairs, whereas its `Foldable` instance folds over the values only.
    /// A `MultiMap` is visited as one pair for each value of a key.
    ///
    /// What is visited when the collection is changed during the loop is unspecified, unless the `forEach`
    /// function of the collection says otherwise.
    ///
    pub trait ForEach[t] {

        ///
        /// The type of elements in the data structure.
        ///
        type Elm: Type

        ///
        /// The effect of `forEach`.
        ///
        type Aef: Eff = {}

        ///
        /// Applies `f` to each element in the data structure.
        ///
        pub def forEach(f: ForEach.Elm[t] -> Unit \ ef, t: t): Unit \ (ef + ForEach.Aef[t])

    }

    ///
    /// Type of `ForEach` views that pair each element with its index.
    ///
    pub enum WithIndex[t](t)

    instance ForEach[WithIndex[t]] with ForEach[t] {
        type Elm = (Int32, ForEach.Elm[t])
        type Aef = ForEach.Aef[t]
        pub def forEach(f: ((Int32, ForEach.Elm[t])) -> Unit \ ef, t: WithIndex[t]): Unit \ ef + ForEach.Aef[t] = region rc {
            let WithIndex.WithIndex(base) = t;
            let indexRef = Ref.fresh(rc, 0);
            base
                |> ForEach.forEach(
                    elm -> {
                        let index = indexRef |> Ref.get;
                        f((index, elm));
                        indexRef |> Ref.put(index + 1)
                    }
                )
        }
    }

    ///
    /// Returns a view for `xs` that wraps each element with its index.
    ///
    pub def withIndex(xs: c): WithIndex[c] with ForEach[c] = WithIndex.WithIndex(xs)

    ///
    /// Type of `ForEach` views that filter out elements that do not match a predicate.
    ///
    pub enum WithFilter[t, a](a -> Bool, t)

    instance ForEach[WithFilter[t, a]] with ForEach[t] where ForEach.Elm[t] ~ a {
        type Elm = a
        type Aef = ForEach.Aef[t]
        pub def forEach(f: a -> Unit \ ef, t: WithFilter[t, a]): Unit \ ef + ForEach.Aef[t] =
            let WithFilter.WithFilter(p, base) = t;
            base |> ForEach.forEach(elm -> if (p(elm)) { f(elm) })
    }

    ///
    /// Returns a view for `xs` that filters out elements that don't match `p`.
    ///
    pub def withFilter(p: a -> Bool, xs: c): WithFilter[c, a] with ForEach[c] where ForEach.Elm[c] ~ a = WithFilter.WithFilter(p, xs)

    ///
    /// Type of `ForEach` views that apply a mapping function to each element.
    ///
    pub enum WithMap[t, a, b](a -> b, t)

    instance ForEach[WithMap[t, a, b]] with ForEach[t] where ForEach.Elm[t] ~ a {
        type Elm = b
        type Aef = ForEach.Aef[t]
        pub def forEach(f: b -> Unit \ ef, t: WithMap[t, a, b]): Unit \ ef + ForEach.Aef[t] =
            let WithMap.WithMap(mapper, base) = t;
            base |> ForEach.forEach(elm -> f(mapper(elm)))
    }

    ///
    /// Returns a view for `xs` that applies `f` to each element.
    ///
    pub def withMap(f: a -> b, xs: c): WithMap[c, a, b] with ForEach[c] = WithMap.WithMap(f, xs)

    ///
    /// Type of views that zip two `Iterable` instances together.
    ///
    pub enum WithZip[s, t](s, t)

    instance ForEach[WithZip[s, t]] with Iterable[s], Iterable[t] {
        type Elm = (Iterable.Elm[s], Iterable.Elm[t])
        type Aef = Iterable.Aef[s] + Iterable.Aef[t]
        pub def forEach(f: ((Iterable.Elm[s], Iterable.Elm[t])) -> Unit \ ef, t: WithZip[s, t]): Unit \ ef + Iterable.Aef[s] + Iterable.Aef[t] =
            let WithZip.WithZip(xs, ys) = t;
            region rc {
                (Iterable.iterator(rc, xs) `Iterator.zip` Iterable.iterator(rc, ys)) |> Iterator.forEach(f)
            }

    }

    ///
    /// Returns a view that zips `left` and `right` together.
    ///
    pub def withZip(left: s, right: t): WithZip[s, t] with Iterable[s], Iterable[t] = WithZip.WithZip(left, right)

}
