/*
 *  Copyright 2021 Magnus Madsen
 *
 * Use of this source code is governed by the Apache 2.0 license
 * that can be found in the LICENSE.md file.
 */
/// Functions for boxing and unboxing values, and for lifting functions to operate on boxed values.
pub mod Fixpoint3.Boxable {
    import java.lang.Object

    use Vector.get
    use Fixpoint3.Boxed

    ///
    /// Boxes the given `x`.
    ///
    @Inline @LoweringTargetDatalog
    pub def box(x: a): Boxed with Order[a] = {
        use Reflect.JvmValue;
        match Reflect.reflectValue(x) {
            case JvmValue.JvmBool(v) => Boxed.BoxedBool(v)
            case JvmValue.JvmChar(v) => Boxed.BoxedChar(v)
            case JvmValue.JvmInt8(v) => Boxed.BoxedInt8(v)
            case JvmValue.JvmInt16(v) => Boxed.BoxedInt16(v)
            case JvmValue.JvmInt32(v) => Boxed.BoxedInt32(v)
            case JvmValue.JvmInt64(v) => Boxed.BoxedInt64(v)
            case JvmValue.JvmFloat32(v) => Boxed.BoxedFloat32(v)
            case JvmValue.JvmFloat64(v) => Boxed.BoxedFloat64(v)
            case JvmValue.JvmObject(v) =>
                let cmp = (o1, o2) -> Order.compare(unchecked_cast(o1 as a), unchecked_cast(o2 as a));
                Boxed.BoxedObject(v, cmp)
        }
    }

    ///
    /// Unboxes the given `x`.
    ///
    @LoweringTargetDatalog
    pub def unbox(x: Boxed): a = match Reflect.reflectType((Proxy.Proxy: Proxy[a])) {
        case Reflect.JvmType.JvmBool => match x {
            case Boxed.BoxedBool(v) => unchecked_cast(v as a)
            case _                  => bug("unreachable: expected BoxedBool")
        }
        case Reflect.JvmType.JvmChar => match x {
            case Boxed.BoxedChar(v) => unchecked_cast(v as a)
            case _                  => bug("unreachable: expected BoxedChar")
        }
        case Reflect.JvmType.JvmInt8 => match x {
            case Boxed.BoxedInt8(v) => unchecked_cast(v as a)
            case _                  => bug("unreachable: expected BoxedInt8")
        }
        case Reflect.JvmType.JvmInt16 => match x {
            case Boxed.BoxedInt16(v) => unchecked_cast(v as a)
            case _                   => bug("unreachable: expected BoxedInt16")
        }
        case Reflect.JvmType.JvmInt32 => match x {
            case Boxed.BoxedInt32(v) => unchecked_cast(v as a)
            case _                   => bug("unreachable: expected BoxedInt32")
        }
        case Reflect.JvmType.JvmInt64 => match x {
            case Boxed.BoxedInt64(v) => unchecked_cast(v as a)
            case _                   => bug("unreachable: expected BoxedInt64")
        }
        case Reflect.JvmType.JvmFloat32 => match x {
            case Boxed.BoxedFloat32(v) => unchecked_cast(v as a)
            case _                     => bug("unreachable: expected BoxedFloat32")
        }
        case Reflect.JvmType.JvmFloat64 => match x {
            case Boxed.BoxedFloat64(v) => unchecked_cast(v as a)
            case _                     => bug("unreachable: expected BoxedFloat64")
        }
        case Reflect.JvmType.JvmObject => match x {
            case Boxed.BoxedObject(v, _) => unchecked_cast(v as a)
            case _                       => bug("unreachable: expected BoxedObject")
        }
    }

    ///
    /// Lifts the given function `f` to operate on boxed values.
    ///
    /// Note: Accepts a curried function, but returns a non-curried function.
    ///
    @LoweringTargetDatalog
    def lift1(f: t1 -> t): Boxed -> Boxed with Order[t1], Order[t] =
        (b1: Boxed) -> box(f(unbox(b1)))

    ///
    /// Lifts the given function `f` to operate on boxed values.
    ///
    /// Note: Accepts a curried function, but returns a non-curried function.
    ///
    @LoweringTargetDatalog
    pub def lift2(f: t1 -> t2 -> t): Boxed -> Boxed -> Boxed with Order[t1], Order[t2], Order[t] =
        (b1: Boxed) -> (b2: Boxed) -> box(f(unbox(b1), unbox(b2)))

    ///
    /// Lifts the given function `f` to operate on boxed values.
    ///
    /// Note: Accepts a curried function, but returns a non-curried function.
    ///
    @LoweringTargetDatalog
    def lift3(f: t1 -> t2 -> t3 -> t): Boxed -> Boxed -> Boxed -> Boxed with Order[t1], Order[t2], Order[t3], Order[t] =
        (b1: Boxed) -> (b2: Boxed) -> (b3: Boxed) -> box(f(unbox(b1), unbox(b2), unbox(b3)))

    ///
    /// Lifts the given function `f` to operate on boxed values.
    ///
    /// Note: Accepts a curried function, but returns a non-curried function.
    ///
    @LoweringTargetDatalog
    def lift4(f: t1 -> t2 -> t3 -> t4 -> t): Boxed -> Boxed -> Boxed -> Boxed -> Boxed with Order[t1], Order[t2], Order[t3], Order[t4], Order[t] =
        (b1: Boxed) -> (b2: Boxed) -> (b3: Boxed) -> (b4: Boxed) -> box(f(unbox(b1), unbox(b2), unbox(b3), unbox(b4)))

    ///
    /// Lifts the given function `f` to operate on boxed values.
    ///
    /// Note: Accepts a curried function, but returns a non-curried function.
    ///
    @LoweringTargetDatalog
    def lift5(f: t1 -> t2 -> t3 -> t4 -> t5 -> t): Boxed -> Boxed -> Boxed -> Boxed -> Boxed -> Boxed with Order[t1], Order[t2], Order[t3], Order[t4], Order[t5], Order[t] =
        (b1: Boxed) -> (b2: Boxed) -> (b3: Boxed) -> (b4: Boxed) -> (b5: Boxed) -> box(f(unbox(b1), unbox(b2), unbox(b3), unbox(b4), unbox(b5)))

    ///
    /// Lifts the given Boolean-valued function `f` to operate on boxed values.
    ///
    @LoweringTargetDatalog
    def lift1b(f: t1 -> Bool): Boxed -> Bool with Order[t1] =
        (b1: Boxed) -> f(unbox(b1))

    ///
    /// Lifts the given Boolean-valued function `f` to operate on boxed values.
    ///
    /// Note: Accepts a curried function, but returns a non-curried function.
    ///
    @LoweringTargetDatalog
    pub def lift2b(f: t1 -> t2 -> Bool): Boxed -> Boxed -> Bool with Order[t1], Order[t2] =
        (b1: Boxed) -> (b2: Boxed) -> f(unbox(b1), unbox(b2))

    ///
    /// Lifts the given Boolean-valued function `f` to operate on boxed values.
    ///
    /// Note: Accepts a curried function, but returns a non-curried function.
    ///
    @LoweringTargetDatalog
    def lift3b(f: t1 -> t2 -> t3 -> Bool): Boxed -> Boxed -> Boxed -> Bool with Order[t1], Order[t2], Order[t3] =
        (b1: Boxed) -> (b2: Boxed) -> (b3: Boxed) -> f(unbox(b1), unbox(b2), unbox(b3))

    ///
    /// Lifts the given Boolean-valued function `f` to operate on boxed values.
    ///
    /// Note: Accepts a curried function, but returns a non-curried function.
    ///
    @LoweringTargetDatalog
    def lift4b(f: t1 -> t2 -> t3 -> t4 -> Bool): Boxed -> Boxed -> Boxed -> Boxed -> Bool with Order[t1], Order[t2], Order[t3], Order[t4] =
        (b1: Boxed) -> (b2: Boxed) -> (b3: Boxed) -> (b4: Boxed) -> f(unbox(b1), unbox(b2), unbox(b3), unbox(b4))

    ///
    /// Lifts the given Boolean-valued function `f` to operate on boxed values.
    ///
    /// Note: Accepts a curried function, but returns a non-curried function.
    ///
    @LoweringTargetDatalog
    def lift5b(f: t1 -> t2 -> t3 -> t4 -> t5 -> Bool): Boxed -> Boxed -> Boxed -> Boxed -> Boxed -> Bool with Order[t1], Order[t2], Order[t3], Order[t4], Order[t5] =
        (b1: Boxed) -> (b2: Boxed) -> (b3: Boxed) -> (b4: Boxed) -> (b5: Boxed) -> f(unbox(b1), unbox(b2), unbox(b3), unbox(b4), unbox(b5))

    /// Lifts the given vector `f` of 1-tuples to a functional on boxed values that ignores its argument.
    @LoweringTargetDatalog
    def lift0X1(f: Vector[(o1)]): Vector[Boxed] -> Vector[Vector[Boxed]]
        with Order[o1] =
        (_: Vector[Boxed]) ->
            let g = match (o1) -> Vector#{box(o1)};
            Vector.map(g, f)

    /// Lifts the given vector `f` of 2-tuples to a functional on boxed values that ignores its argument.
    @LoweringTargetDatalog
    def lift0X2(f: Vector[(o1, o2)]): Vector[Boxed] -> Vector[Vector[Boxed]]
        with Order[o1], Order[o2] =
        (_: Vector[Boxed]) ->
            let g = match (o1, o2) -> Vector#{box(o1), box(o2)};
            Vector.map(g, f)

    /// Lifts the given vector `f` of 3-tuples to a functional on boxed values that ignores its argument.
    @LoweringTargetDatalog
    def lift0X3(f: Vector[(o1, o2, o3)]): Vector[Boxed] -> Vector[Vector[Boxed]]
        with Order[o1], Order[o2], Order[o3] =
        (_: Vector[Boxed]) ->
            let g = match (o1, o2, o3) -> Vector#{box(o1), box(o2), box(o3)};
            Vector.map(g, f)

    /// Lifts the given vector `f` of 4-tuples to a functional on boxed values that ignores its argument.
    @LoweringTargetDatalog
    def lift0X4(f: Vector[(o1, o2, o3, o4)]): Vector[Boxed] -> Vector[Vector[Boxed]]
        with Order[o1], Order[o2], Order[o3], Order[o4] =
        (_: Vector[Boxed]) ->
            let g = match (o1, o2, o3, o4) -> Vector#{box(o1), box(o2), box(o3), box(o4)};
            Vector.map(g, f)

    /// Lifts the given vector `f` of 5-tuples to a functional on boxed values that ignores its argument.
    @LoweringTargetDatalog
    def lift0X5(f: Vector[(o1, o2, o3, o4, o5)]): Vector[Boxed] -> Vector[Vector[Boxed]]
        with Order[o1], Order[o2], Order[o3], Order[o4], Order[o5] =
        (_: Vector[Boxed]) ->
            let g = match (o1, o2, o3, o4, o5) -> Vector#{box(o1), box(o2), box(o3), box(o4), box(o5)};
            Vector.map(g, f)

    /// Lifts the given function `f` of 1 argument returning a vector of 1-tuples to operate on boxed values.
    @LoweringTargetDatalog
    def lift1X1(f: i1 -> Vector[(o1)]): Vector[Boxed] -> Vector[Vector[Boxed]]
        with Order[i1], Order[o1] =
        (v: Vector[Boxed]) ->
            let g = match (o1) -> Vector#{box(o1)};
            Vector.map(g, f(unbox(get(0, v))))

    /// Lifts the given function `f` of 1 argument returning a vector of 2-tuples to operate on boxed values.
    @LoweringTargetDatalog
    def lift1X2(f: i1 -> Vector[(o1, o2)]): Vector[Boxed] -> Vector[Vector[Boxed]]
        with Order[i1], Order[o1], Order[o2] =
        (v: Vector[Boxed]) ->
            let g = match (o1, o2) -> Vector#{box(o1), box(o2)};
            Vector.map(g, f(unbox(get(0, v))))

    /// Lifts the given function `f` of 1 argument returning a vector of 3-tuples to operate on boxed values.
    @LoweringTargetDatalog
    def lift1X3(f: i1 -> Vector[(o1, o2, o3)]): Vector[Boxed] -> Vector[Vector[Boxed]]
        with Order[i1], Order[o1], Order[o2], Order[o3] =
        (v: Vector[Boxed]) ->
            let g = match (o1, o2, o3) -> Vector#{box(o1), box(o2), box(o3)};
            Vector.map(g, f(unbox(get(0, v))))

    /// Lifts the given function `f` of 1 argument returning a vector of 4-tuples to operate on boxed values.
    @LoweringTargetDatalog
    def lift1X4(f: i1 -> Vector[(o1, o2, o3, o4)]): Vector[Boxed] -> Vector[Vector[Boxed]]
        with Order[i1], Order[o1], Order[o2], Order[o3], Order[o4] =
        (v: Vector[Boxed]) ->
            let g = match (o1, o2, o3, o4) -> Vector#{box(o1), box(o2), box(o3), box(o4)};
            Vector.map(g, f(unbox(get(0, v))))

    /// Lifts the given function `f` of 1 argument returning a vector of 5-tuples to operate on boxed values.
    @LoweringTargetDatalog
    def lift1X5(f: i1 -> Vector[(o1, o2, o3, o4, o5)]): Vector[Boxed] -> Vector[Vector[Boxed]]
        with Order[i1], Order[o1], Order[o2], Order[o3], Order[o4], Order[o5] =
        (v: Vector[Boxed]) ->
            let g = match (o1, o2, o3, o4, o5) -> Vector#{box(o1), box(o2), box(o3), box(o4), box(o5)};
            Vector.map(g, f(unbox(get(0, v))))

    /// Lifts the given function `f` of 2 arguments returning a vector of 1-tuples to operate on boxed values.
    @LoweringTargetDatalog
    def lift2X1(f: i1 -> i2 -> Vector[(o1)]): Vector[Boxed] -> Vector[Vector[Boxed]]
        with Order[i1], Order[i2], Order[o1] =
        (v: Vector[Boxed]) ->
            let g = match (o1) -> Vector#{box(o1)};
            Vector.map(g, f(unbox(get(0, v)), unbox(get(1, v))))

    /// Lifts the given function `f` of 2 arguments returning a vector of 2-tuples to operate on boxed values.
    @LoweringTargetDatalog
    def lift2X2(f: i1 -> i2 -> Vector[(o1, o2)]): Vector[Boxed] -> Vector[Vector[Boxed]]
        with Order[i1], Order[i2], Order[o1], Order[o2] =
        (v: Vector[Boxed]) ->
            let g = match (o1, o2) -> Vector#{box(o1), box(o2)};
            Vector.map(g, f(unbox(get(0, v)), unbox(get(1, v))))

    /// Lifts the given function `f` of 2 arguments returning a vector of 3-tuples to operate on boxed values.
    @LoweringTargetDatalog
    def lift2X3(f: i1 -> i2 -> Vector[(o1, o2, o3)]): Vector[Boxed] -> Vector[Vector[Boxed]]
        with Order[i1], Order[i2], Order[o1], Order[o2], Order[o3] =
        (v: Vector[Boxed]) ->
            let g = match (o1, o2, o3) -> Vector#{box(o1), box(o2), box(o3)};
            Vector.map(g, f(unbox(get(0, v)), unbox(get(1, v))))

    /// Lifts the given function `f` of 2 arguments returning a vector of 4-tuples to operate on boxed values.
    @LoweringTargetDatalog
    def lift2X4(f: i1 -> i2 -> Vector[(o1, o2, o3, o4)]): Vector[Boxed] -> Vector[Vector[Boxed]]
        with Order[i1], Order[i2], Order[o1], Order[o2], Order[o3], Order[o4] =
        (v: Vector[Boxed]) ->
            let g = match (o1, o2, o3, o4) -> Vector#{box(o1), box(o2), box(o3), box(o4)};
            Vector.map(g, f(unbox(get(0, v)), unbox(get(1, v))))

    /// Lifts the given function `f` of 2 arguments returning a vector of 5-tuples to operate on boxed values.
    @LoweringTargetDatalog
    def lift2X5(f: i1 -> i2 -> Vector[(o1, o2, o3, o4, o5)]): Vector[Boxed] -> Vector[Vector[Boxed]]
        with Order[i1], Order[i2], Order[o1], Order[o2], Order[o3], Order[o4], Order[o5] =
        (v: Vector[Boxed]) ->
            let g = match (o1, o2, o3, o4, o5) -> Vector#{box(o1), box(o2), box(o3), box(o4), box(o5)};
            Vector.map(g, f(unbox(get(0, v)), unbox(get(1, v))))

    /// Lifts the given function `f` of 3 arguments returning a vector of 1-tuples to operate on boxed values.
    @LoweringTargetDatalog
    def lift3X1(f: i1 -> i2 -> i3 -> Vector[(o1)]): Vector[Boxed] -> Vector[Vector[Boxed]]
        with Order[i1], Order[i2], Order[i3], Order[o1] =
        (v: Vector[Boxed]) ->
            let g = match (o1) -> Vector#{box(o1)};
            Vector.map(g, f(unbox(get(0, v)), unbox(get(1, v)), unbox(get(2, v))))

    /// Lifts the given function `f` of 3 arguments returning a vector of 2-tuples to operate on boxed values.
    @LoweringTargetDatalog
    def lift3X2(f: i1 -> i2 -> i3 -> Vector[(o1, o2)]): Vector[Boxed] -> Vector[Vector[Boxed]]
        with Order[i1], Order[i2], Order[i3], Order[o1], Order[o2] =
        (v: Vector[Boxed]) ->
            let g = match (o1, o2) -> Vector#{box(o1), box(o2)};
            Vector.map(g, f(unbox(get(0, v)), unbox(get(1, v)), unbox(get(2, v))))

    /// Lifts the given function `f` of 3 arguments returning a vector of 3-tuples to operate on boxed values.
    @LoweringTargetDatalog
    def lift3X3(f: i1 -> i2 -> i3 -> Vector[(o1, o2, o3)]): Vector[Boxed] -> Vector[Vector[Boxed]]
        with Order[i1], Order[i2], Order[i3], Order[o1], Order[o2], Order[o3] =
        (v: Vector[Boxed]) ->
            let g = match (o1, o2, o3) -> Vector#{box(o1), box(o2), box(o3)};
            Vector.map(g, f(unbox(get(0, v)), unbox(get(1, v)), unbox(get(2, v))))

    /// Lifts the given function `f` of 3 arguments returning a vector of 4-tuples to operate on boxed values.
    @LoweringTargetDatalog
    def lift3X4(f: i1 -> i2 -> i3 -> Vector[(o1, o2, o3, o4)]): Vector[Boxed] -> Vector[Vector[Boxed]]
        with Order[i1], Order[i2], Order[i3], Order[o1], Order[o2], Order[o3], Order[o4] =
        (v: Vector[Boxed]) ->
            let g = match (o1, o2, o3, o4) -> Vector#{box(o1), box(o2), box(o3), box(o4)};
            Vector.map(g, f(unbox(get(0, v)), unbox(get(1, v)), unbox(get(2, v))))

    /// Lifts the given function `f` of 3 arguments returning a vector of 5-tuples to operate on boxed values.
    @LoweringTargetDatalog
    def lift3X5(f: i1 -> i2 -> i3 -> Vector[(o1, o2, o3, o4, o5)]): Vector[Boxed] -> Vector[Vector[Boxed]]
        with Order[i1], Order[i2], Order[i3], Order[o1], Order[o2], Order[o3], Order[o4], Order[o5] =
        (v: Vector[Boxed]) ->
            let g = match (o1, o2, o3, o4, o5) -> Vector#{box(o1), box(o2), box(o3), box(o4), box(o5)};
            Vector.map(g, f(unbox(get(0, v)), unbox(get(1, v)), unbox(get(2, v))))

    /// Lifts the given function `f` of 4 arguments returning a vector of 1-tuples to operate on boxed values.
    @LoweringTargetDatalog
    def lift4X1(f: i1 -> i2 -> i3 -> i4 -> Vector[(o1)]): Vector[Boxed] -> Vector[Vector[Boxed]]
        with Order[i1], Order[i2], Order[i3], Order[i4], Order[o1] =
        (v: Vector[Boxed]) ->
            let g = match (o1) -> Vector#{box(o1)};
            Vector.map(g, f(unbox(get(0, v)), unbox(get(1, v)), unbox(get(2, v)), unbox(get(3, v))))

    /// Lifts the given function `f` of 4 arguments returning a vector of 2-tuples to operate on boxed values.
    @LoweringTargetDatalog
    def lift4X2(f: i1 -> i2 -> i3 -> i4 -> Vector[(o1, o2)]): Vector[Boxed] -> Vector[Vector[Boxed]]
        with Order[i1], Order[i2], Order[i3], Order[i4], Order[o1], Order[o2] =
        (v: Vector[Boxed]) ->
            let g = match (o1, o2) -> Vector#{box(o1), box(o2)};
            Vector.map(g, f(unbox(get(0, v)), unbox(get(1, v)), unbox(get(2, v)), unbox(get(3, v))))

    /// Lifts the given function `f` of 4 arguments returning a vector of 3-tuples to operate on boxed values.
    @LoweringTargetDatalog
    def lift4X3(f: i1 -> i2 -> i3 -> i4 -> Vector[(o1, o2, o3)]): Vector[Boxed] -> Vector[Vector[Boxed]]
        with Order[i1], Order[i2], Order[i3], Order[i4], Order[o1], Order[o2], Order[o3] =
        (v: Vector[Boxed]) ->
            let g = match (o1, o2, o3) -> Vector#{box(o1), box(o2), box(o3)};
            Vector.map(g, f(unbox(get(0, v)), unbox(get(1, v)), unbox(get(2, v)), unbox(get(3, v))))

    /// Lifts the given function `f` of 4 arguments returning a vector of 4-tuples to operate on boxed values.
    @LoweringTargetDatalog
    def lift4X4(f: i1 -> i2 -> i3 -> i4 -> Vector[(o1, o2, o3, o4)]): Vector[Boxed] -> Vector[Vector[Boxed]]
        with Order[i1], Order[i2], Order[i3], Order[i4], Order[o1], Order[o2], Order[o3], Order[o4] =
        (v: Vector[Boxed]) ->
            let g = match (o1, o2, o3, o4) -> Vector#{box(o1), box(o2), box(o3), box(o4)};
            Vector.map(g, f(unbox(get(0, v)), unbox(get(1, v)), unbox(get(2, v)), unbox(get(3, v))))

    /// Lifts the given function `f` of 4 arguments returning a vector of 5-tuples to operate on boxed values.
    @LoweringTargetDatalog
    def lift4X5(f: i1 -> i2 -> i3 -> i4 -> Vector[(o1, o2, o3, o4, o5)]): Vector[Boxed] -> Vector[Vector[Boxed]]
        with Order[i1], Order[i2], Order[i3], Order[i4], Order[o1], Order[o2], Order[o3], Order[o4], Order[o5] =
        (v: Vector[Boxed]) ->
            let g = match (o1, o2, o3, o4, o5) -> Vector#{box(o1), box(o2), box(o3), box(o4), box(o5)};
            Vector.map(g, f(unbox(get(0, v)), unbox(get(1, v)), unbox(get(2, v)), unbox(get(3, v))))

    /// Lifts the given function `f` of 5 arguments returning a vector of 1-tuples to operate on boxed values.
    @LoweringTargetDatalog
    def lift5X1(f: i1 -> i2 -> i3 -> i4 -> i5 -> Vector[(o1)]): Vector[Boxed] -> Vector[Vector[Boxed]]
        with Order[i1], Order[i2], Order[i3], Order[i4], Order[i5], Order[o1] =
        (v: Vector[Boxed]) ->
            let g = match (o1) -> Vector#{box(o1)};
            Vector.map(g, f(unbox(get(0, v)), unbox(get(1, v)), unbox(get(2, v)), unbox(get(3, v)), unbox(get(4, v))))

    /// Lifts the given function `f` of 5 arguments returning a vector of 2-tuples to operate on boxed values.
    @LoweringTargetDatalog
    def lift5X2(f: i1 -> i2 -> i3 -> i4 -> i5 -> Vector[(o1, o2)]): Vector[Boxed] -> Vector[Vector[Boxed]]
        with Order[i1], Order[i2], Order[i3], Order[i4], Order[i5], Order[o1], Order[o2] =
        (v: Vector[Boxed]) ->
            let g = match (o1, o2) -> Vector#{box(o1), box(o2)};
            Vector.map(g, f(unbox(get(0, v)), unbox(get(1, v)), unbox(get(2, v)), unbox(get(3, v)), unbox(get(4, v))))

    /// Lifts the given function `f` of 5 arguments returning a vector of 3-tuples to operate on boxed values.
    @LoweringTargetDatalog
    def lift5X3(f: i1 -> i2 -> i3 -> i4 -> i5 -> Vector[(o1, o2, o3)]): Vector[Boxed] -> Vector[Vector[Boxed]]
        with Order[i1], Order[i2], Order[i3], Order[i4], Order[i5], Order[o1], Order[o2], Order[o3] =
        (v: Vector[Boxed]) ->
            let g = match (o1, o2, o3) -> Vector#{box(o1), box(o2), box(o3)};
            Vector.map(g, f(unbox(get(0, v)), unbox(get(1, v)), unbox(get(2, v)), unbox(get(3, v)), unbox(get(4, v))))

    /// Lifts the given function `f` of 5 arguments returning a vector of 4-tuples to operate on boxed values.
    @LoweringTargetDatalog
    def lift5X4(f: i1 -> i2 -> i3 -> i4 -> i5 -> Vector[(o1, o2, o3, o4)]): Vector[Boxed] -> Vector[Vector[Boxed]]
        with Order[i1], Order[i2], Order[i3], Order[i4], Order[i5], Order[o1], Order[o2], Order[o3], Order[o4] =
        (v: Vector[Boxed]) ->
            let g = match (o1, o2, o3, o4) -> Vector#{box(o1), box(o2), box(o3), box(o4)};
            Vector.map(g, f(unbox(get(0, v)), unbox(get(1, v)), unbox(get(2, v)), unbox(get(3, v)), unbox(get(4, v))))

    /// Lifts the given function `f` of 5 arguments returning a vector of 5-tuples to operate on boxed values.
    @LoweringTargetDatalog
    def lift5X5(f: i1 -> i2 -> i3 -> i4 -> i5 -> Vector[(o1, o2, o3, o4, o5)]): Vector[Boxed] -> Vector[Vector[Boxed]]
        with Order[i1], Order[i2], Order[i3], Order[i4], Order[i5], Order[o1], Order[o2], Order[o3], Order[o4], Order[o5] =
        (v: Vector[Boxed]) ->
            let g = match (o1, o2, o3, o4, o5) -> Vector#{box(o1), box(o2), box(o3), box(o4), box(o5)};
            Vector.map(g, f(unbox(get(0, v)), unbox(get(1, v)), unbox(get(2, v)), unbox(get(3, v)), unbox(get(4, v))))

}
