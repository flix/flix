mod Test.Handler.BoolOp {

    use Assert.assertEq;

    eff Ask {
        def ask(x: Int32): Bool
    }

    ///
    /// Runs `f` with a handler that answers `true` for an even number and `false` for an odd number.
    ///
    def answer(f: Unit -> a \ Ask): a =
        run {
            f()
        } with handler Ask {
            def ask(x, k) = k(Int32.modulo(x, 2) == 0)
        }

    @DontInline
    def second(_x: Int32, y: Bool): Bool = y

    ///
    /// In each of the following functions the right operand of an `and` or an `or` performs an
    /// effect operation, and the `and` or the `or` is itself an operand of another expression.
    ///

    @DontInline
    def tupleAnd(b: Bool): (Int32, Bool) \ Ask = (1, b and Ask.ask(2))

    @DontInline
    def tupleOr(b: Bool): (Bool, Int32) \ Ask = (b or Ask.ask(3), 1)

    @DontInline
    def argAnd(b: Bool): Bool \ Ask = second(1, b and Ask.ask(2))

    @DontInline
    def equalAnd(b: Bool): Bool \ Ask = b == (b and Ask.ask(3))

    @DontInline
    def nestedAnd(b: Bool): (Int32, Bool) \ Ask = (1, b and (b and Ask.ask(2)))

    @Test
    def testTupleAnd01(): Unit \ Assert =
        assertEq(expected = (1, true), answer(() -> tupleAnd(true)))

    @Test
    def testTupleAnd02(): Unit \ Assert =
        // The effect operation is not performed.
        assertEq(expected = (1, false), answer(() -> tupleAnd(false)))

    @Test
    def testTupleOr01(): Unit \ Assert =
        assertEq(expected = (false, 1), answer(() -> tupleOr(false)))

    @Test
    def testTupleOr02(): Unit \ Assert =
        // The effect operation is not performed.
        assertEq(expected = (true, 1), answer(() -> tupleOr(true)))

    @Test
    def testArgAnd01(): Unit \ Assert =
        assertEq(expected = true, answer(() -> argAnd(true)))

    @Test
    def testEqualAnd01(): Unit \ Assert =
        assertEq(expected = false, answer(() -> equalAnd(true)))

    @Test
    def testNestedAnd01(): Unit \ Assert =
        assertEq(expected = (1, true), answer(() -> nestedAnd(true)))

}
