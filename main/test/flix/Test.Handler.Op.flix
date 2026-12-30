mod Test.Handler.Op {

    use Assert.assertEq

    // An operation can be named by a math name or by a user-defined operator, and so can its handler.
    eff MathOp {
        def ⊕(x: Int32, y: Int32): Int32
        def ⊖(x: Int32, y: Int32): Int32
    }

    eff UserOp {
        def <+++>(x: Int32, y: Int32): Int32
    }

    @Test
    def testHandlerMathOp01(): Unit \ Assert =
        let r = run {
            MathOp.⊕(1, 2) + (10 `MathOp.⊖` 4)
        } with handler MathOp {
            def ⊖(x, y, k) = k(x - y)
            def ⊕(x, y, k) = k(x + y)
        };
        assertEq(expected = 9, r)

    @Test
    def testHandlerUserOp01(): Unit \ Assert =
        let r = run {
            UserOp.<+++>(1, 2)
        } with handler UserOp {
            def <+++>(x, y, k) = k(x + y)
        };
        assertEq(expected = 3, r)

}
