mod Test.Handler.Op {

    use Assert.assertEq

    // An operation can be named by a math name or by a user-defined operator, and so can its handler.
    eff Sym {
        def ⊙(x: Int32, y: Int32): Int32
    }

    eff Gen {
        def <+++>(x: Int32, y: Int32): Int32
    }

    eff Mix {
        def op(x: Int32): Int32
        def ⊕(x: Int32, y: Int32): Int32
        def ⊖(x: Int32, y: Int32): Int32
    }

    @Test
    def testHandlerMathOp01(): Unit \ Assert =
        let r = run {
            Sym.⊙(1, 2)
        } with handler Sym {
            def ⊙(x, y, k) = k(x + y)
        };
        assertEq(expected = 3, r)

    @Test
    def testHandlerMathOp02(): Unit \ Assert =
        let r = run {
            1 `Sym.⊙` 2
        } with handler Sym {
            def ⊙(x, y, k) = k(x + y)
        };
        assertEq(expected = 3, r)

    @Test
    def testHandlerMathOp03(): Unit \ Assert =
        use Test.Handler.Op.Sym.⊙;
        let r = run {
            (1 ⊙ 2) ⊙ 3
        } with handler Sym {
            def ⊙(x, y, k) = k(10 * x + y)
        };
        assertEq(expected = 123, r)

    // Each operation is matched with its own handler.
    @Test
    def testHandlerMathOp04(): Unit \ Assert =
        let r = run {
            Mix.op(Mix.⊕(1, 2)) + Mix.⊖(10, 4)
        } with handler Mix {
            def ⊖(x, y, k) = k(x - y)
            def op(x, k) = k(100 * x)
            def ⊕(x, y, k) = k(x + y)
        };
        assertEq(expected = 306, r)

    @Test
    def testHandlerUserOp01(): Unit \ Assert =
        let r = run {
            Gen.<+++>(1, 2)
        } with handler Gen {
            def <+++>(x, y, k) = k(x + y)
        };
        assertEq(expected = 3, r)

    @Test
    def testHandlerUserOp02(): Unit \ Assert =
        let r = run {
            1 `Gen.<+++>` 2
        } with handler Gen {
            def <+++>(x, y, k) = k(x + y)
        };
        assertEq(expected = 3, r)

}
