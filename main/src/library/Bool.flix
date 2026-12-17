/*
 * Copyright 2020 Magnus Madsen
 *
 * Use of this source code is governed by the Apache 2.0 license
 * that can be found in the LICENSE.md file.
 */

instance LowerBound[Bool] {
    pub def minValue(): Bool = false
}

instance UpperBound[Bool] {
    pub def maxValue(): Bool = true
}

///
/// Type of boolean values, and its functions.
///
pub mod Bool {

    import java.lang.Boolean

    ///
    /// Returns `true` if `x` implies `y` logically holds.
    ///
    pub def ==>(x: Bool, y: Bool): Bool = not x or y

    ///
    /// Returns true if `x` implies `y` and vise versa.
    ///
    pub def <==>(x: Bool, y: Bool): Bool = x == y

    ///
    /// Calls `f` if `cond` is true.
    ///
    pub def runIf(f: Unit -> Unit \ ef, cond: Bool): Unit \ ef = if (cond) { f() }

    ///
    /// Get the primitive Bool value from its object representation (i.e. Boolean).
    ///
    /// This function is expected to be used when marshaling Bools from Java. Generally in Flix
    /// code you should not need to use `Boolean`.
    ///
    pub def booleanValue(b: Boolean): Bool =
        b.booleanValue()

    ///
    /// Convert a Bool value to its object representation (i.e. Boolean).
    ///
    /// This function is expected to be used when marshaling Bools to Java. Generally in Flix
    /// code you should not need to use `Boolean`.
    ///
    pub def valueOf(b: Bool): Boolean =
        Boolean.valueOf(b)

}
