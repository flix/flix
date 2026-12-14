/*
 * Copyright 2019 Stephen Tetley
 *
 * Use of this source code is governed by the Apache 2.0 license
 * that can be found in the LICENSE.md file.
 */

///
/// Type of mutable string builders, and its functions.
///
pub mod StringBuilder {

    use IoError.IoError

    import java.lang.{StringBuilder => JStringBuilder}

    ///
    /// Type of mutable string builders.
    ///
    pub enum StringBuilder[_: Region](JStringBuilder)

    instance Writable[StringBuilder[r1]] {

        type Elm = Char

        type Aef = Write[r1]

        pub def write(buffer: Array[Char, r2], sb: StringBuilder[r1]): Result[IoError, Int32] \ { Write[r1], Read[r2] } =
            let len = Array.length(buffer);
            Array.forEach(c -> StringBuilder.append(c, sb), buffer);
            Ok(len)

    }

    ///
    /// Returns a new mutable StringBuilder.
    ///
    pub def empty(_: Region[r]): StringBuilder[r] \ Write[r] =
        StringBuilder(unsafe IO as Write[r] { new JStringBuilder() })

    ///
    /// Append `x` to the StringBuilder `sb`.
    ///
    pub def append(x: a, sb: StringBuilder[r]): Unit \ Write[r] with ToString[a] =
        let s = ToString.toString(x);
        s `appendString` sb;
        ()

    ///
    /// Append the String `s` to the StringBuilder `sb`.
    ///
    pub def appendString(s: String, sb: StringBuilder[r]): Unit \ Write[r] =
        let StringBuilder(msb) = sb;
        discard unsafe IO as Write[r] { msb.append(s) }

    ///
    /// Append the code point `cp` to the StringBuilder `sb`.
    ///
    pub def appendCodePoint(cp: Int32, sb: StringBuilder[r]): Unit \ Write[r] =
        let StringBuilder(msb) = sb;
        discard unsafe IO as Write[r] { msb.appendCodePoint(cp) }

    ///
    /// Append the system line separator to the StringBuilder `sb`.
    ///
    pub def appendLineSeparator(sb: StringBuilder[r]): Unit \ Write[r] =
        String.lineSeparator() `appendString` sb

    ///
    /// Append the String `s` followed by the system line separator to the StringBuilder `sb`.
    ///
    pub def appendLine(s: String, sb: StringBuilder[r]): Unit \ Write[r] =
        s `appendString` sb;
        appendLineSeparator(sb)

    ///
    /// Appends `f(x)` to the string builder `sb`.
    ///
    pub def appendLineWith(f: a -> String \ ef, x: a, sb: StringBuilder[r]): Unit \ { ef, Write[r] } =
        f(x) `appendString` sb;
        appendLineSeparator(sb)

    ///
    /// Appends each string in the collection `xs` to the string builder `sb`.
    ///
    pub def appendLines(xs: c, sb: StringBuilder[r]): Unit \ { ForEach.Aef[c], Write[r] } with ForEach[c] where ForEach.Elm[c] ~ String =
        foreach (x <- xs) {
            appendLine(x, sb)
        }

    ///
    /// Appends `f(x)` for each x in the collection `xs` to the string builder `sb`.
    ///
    pub def appendLinesWith(f: a -> String \ ef, xs: c, sb: StringBuilder[r]): Unit \ { ef, ForEach.Aef[c], Write[r] } with ForEach[c] where ForEach.Elm[c] ~ a =
        foreach (x <- xs) {
            appendLineWith(f, x, sb)
        }

    ///
    /// Appends each string in the collection `xs` to the string builder `sb`, separating each pair of strings with `sep`.
    ///
    pub def intercalate(sep: String, xs: c, sb: StringBuilder[r]): Unit \ { ForEach.Aef[c], Write[r] } with ForEach[c] where ForEach.Elm[c] ~ String = region rc {
        let first = Ref.fresh(rc, true);
        foreach (s <- xs) {
            if (Ref.get(first)) {
                Ref.put(false, first)
            } else {
                appendString(sep, sb)
            };
            appendString(s, sb)
        }
    }

    ///
    /// Returns an iterator over `sb`.
    ///
    pub def iterator(rc: Region[r1], sb: StringBuilder[r2]): Iterator[Char, { Read[r1], Write[r1], Read[r2] }, r1] \ { Write[r1], Read[r2] } =
        let StringBuilder(msb) = sb;
        Iterator.range(rc, 0, length(sb)) |> Iterator.map(i -> unsafe IO as Read[r2] { msb.charAt(i) })

    ///
    /// Return the number of characters in the StringBuilder `sb`.
    ///
    pub def length(sb: StringBuilder[r]): Int32 \ Read[r] =
        let StringBuilder(msb) = sb;
        unsafe IO as Read[r] { msb.length() }

    ///
    /// Return the number of characters in the StringBuilder `sb`.
    ///
    pub def size(sb: StringBuilder[r]): Int32 \ Read[r] = length(sb)

    ///
    /// Sets the length of the StringBuilder `sb`.
    ///
    pub def setLength(newLength: Int32, sb: StringBuilder[r]): Unit \ Write[r] =
        let StringBuilder.StringBuilder(msb) = sb;
        unsafe IO as Write[r] { msb.setLength(newLength) }

    ///
    /// Convert the StringBuilder `sb` to a string.
    ///
    pub def toString(sb: StringBuilder[r]): String \ Read[r] =
        let StringBuilder(msb) = sb;
        unsafe IO as Read[r] { msb.toString() }

}
