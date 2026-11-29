/*
 *  Copyright 2025 Ry Wiese
 *
 * Use of this source code is governed by the Apache 2.0 license
 * that can be found in the LICENSE.md file.
 */

///
/// Type of writers that encode chars into bytes, and its functions.
///
pub mod EncodingWriter {

    import java.nio.charset.CharsetEncoder
    import java.nio.charset.CodingErrorAction
    import java.nio.ByteBuffer
    import java.nio.CharBuffer

    ///
    /// Type of writers that encode chars into bytes.
    ///
    /// An `EncodingWriter` adapts a `Writable` of bytes to a `Writable` of chars.
    ///
    /// `byteWriter`: the underlying byte writer, an instance of `Writable` where `Writable.Elm[t] ~ Int8`.
    /// `encoder`: used to encode bytes before writing them to the `byteReader`.
    ///
    pub enum EncodingWriter[t]({encoder = CharsetEncoder, byteWriter = t})

    instance Writable[EncodingWriter[t]] with Writable[t] where Writable.Elm[t] ~ Int8 {

        type Elm = Char

        type Aef = Writable.Aef[t]

        pub def write(buffer: Array[Char, r], writer: EncodingWriter[t]): Result[IoError, Int32] \ { Writable.Aef[t], Read[r] } = EncodingWriter.write(buffer, writer)

    }

    ///
    /// Wraps `byteWriter` in an `EncodingWriter`.
    ///
    pub def wrap(charset: CharacterSet, byteWriter: t): EncodingWriter[t] \ IO =
        let CharacterSet.CharacterSet(cs) = charset;
        EncodingWriter({
            encoder    = cs.newEncoder().onMalformedInput(CodingErrorAction.REPLACE).onUnmappableCharacter(CodingErrorAction.REPLACE),
            byteWriter = byteWriter
        })

    ///
    /// Reads `k` items from `src` and writes them to `writer`.
    ///
    /// Returns `Ok(k)` to signify that `k` items were successfully read and written to `r`.
    ///
    /// Guarantees that `0 <= k <= length(b)`.
    ///
    /// Returns `Err(e)` if some underlying I/O error occurs.
    ///
    pub def write(src: Array[Char, r], writer: EncodingWriter[t]): Result[IoError, Int32] \ { Writable.Aef[t], Read[r] } with Writable[t] where Writable.Elm[t] ~ Int8 =
        let EncodingWriter.EncodingWriter({encoder, byteWriter}) = writer;
        region rc {
            let dest = encoder |> encode(rc, src);
            forM (
                _ <- byteWriter |> writeBytes(rc, dest)
            ) yield {
                src |> Array.length
            }
        }

    ///
    /// Encodes the chars in `src` using `encoder`.
    ///
    /// Returns an array of the encoded bytes whose size is the number of bytes encoded.
    ///
    def encode(rc: Region[r2], src: Array[Char, r1], encoder: CharsetEncoder): Array[Int8, r2] \ { Read[r1], Read[r2], Write[r2] } =
        // Encoding is effectively a pure operation, so IO is casted away
        def do() = {
            let numChars = Array.length(src);
            let maxBytesPerChar = encoder.maxBytesPerChar() |> Float32.ceil |> Float32.clampToInt32(min = 1, max = Int32.maxValue(), nanValue = 4);
            let dest: Array[Int8, r2] = Array.empty(rc, numChars * maxBytesPerChar);
            let charBuffer = CharBuffer.wrap(src);
            let byteBuffer = ByteBuffer.wrap(dest);
            encoder |> encodeBuffered(rc, charBuffer, byteBuffer)
        };
        checked_ecast(unsafe IO { do() })

    ///
    /// Encodes the chars from `charBuffer` into `byteBuffer` using `encoder`.
    ///
    /// Returns an array of the encoded bytes whose size is the number of bytes encoded.
    ///
    def encodeBuffered(rc: Region[r], charBuffer: CharBuffer, byteBuffer: ByteBuffer, encoder: CharsetEncoder): Array[Int8, r] \ { Read[r], Write[r] } =
        // Encoding is effectively a pure operation, so IO is casted away
        def do() = {
            let result = encoder.encode(charBuffer, byteBuffer, false);
            let bytesEncoded = byteBuffer.position();
            let dest = byteBuffer.array() |> Array.take(rc, bytesEncoded);
            if (result.isOverflow()) {
                charBuffer.flip();
                byteBuffer.clear();
                let rest = encoder |> encodeBuffered(rc, charBuffer, byteBuffer);
                Array.append(rc, dest, rest)
            } else {
                dest
            }
        };
        checked_ecast(unsafe { Read[Global], IO } { do() })

    ///
    /// Writes all bytes from `dest` into `byteWriter`.
    ///
    def writeBytes(rc: Region[r], dest: Array[Int8, r], byteWriter: t): Result[IoError, Unit] \ { Writable.Aef[t], Read[r], Write[r] } with Writable[t] where Writable.Elm[t] ~ Int8 =
        def loop(arr) = {
            if (Array.isEmpty(arr)) {
                Ok(())
            } else {
                forM (
                    bytesWritten <- Writable.write(arr, byteWriter);
                    _ <- loop(arr |> Array.drop(rc, bytesWritten))
                ) yield ()
            }
        };
        loop(dest)

}
