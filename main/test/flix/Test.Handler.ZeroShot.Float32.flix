mod Test.Handler.ZeroShot.Float32 {

    use Assert.{assertEq, assertTrue};

    eff Exc {
        def raise(): Float32
    }

    @Test
    def testLinear01(): Unit \ Assert =
        def f1() = Exc.raise();
        let result = run {
            f1()
        } with handler Exc {
            def raise(_k) = 42.0f32
        };
        assertEq(expected = 42.0f32, result)

    @Test
    def testLinear02(): Unit \ Assert =
        def f1() = Exc.raise();
        def f2() = { discard f1(); bug("unreachable: handler does not resume") };
        let result = run {
            f2()
        } with handler Exc {
            def raise(_k) = 42.0f32
        };
        assertEq(expected = 42.0f32, result)

    @Test
    def testLinear03(): Unit \ Assert =
        def f1() = Exc.raise();
        def f2() = { discard f1(); bug("unreachable: handler does not resume") };
        def f3() = { discard f2(); bug("unreachable: handler does not resume") };
        let result = run {
            f3()
        } with handler Exc {
            def raise(_k) = 42.0f32
        };
        assertEq(expected = 42.0f32, result)

    @Test
    def testRecursiveLetRec01(): Unit \ Assert =
        def f() = Exc.raise();
        def r(x) = if (x == 0) f() else { discard r(x - 1); bug("unreachable: handler does not resume") } ;
        let result = run {
            r(0)
        } with handler Exc {
            def raise(_k) = 42.0f32
        };
        assertEq(expected = 42.0f32, result)

    @Test
    def testRecursiveLetRec02(): Unit \ Assert =
        def f() = Exc.raise();
        def r(x) = if (x == 0) f() else { discard r(x - 1); bug("unreachable: handler does not resume") } ;
        let result = run {
            r(1)
        } with handler Exc {
            def raise(_k) = 42.0f32
        };
        assertEq(expected = 42.0f32, result)

    @Test
    def testRecursiveLetRec03(): Unit \ Assert =
        def f() = Exc.raise();
        def r(x) = if (x == 0) f() else { discard r(x - 1); bug("unreachable: handler does not resume") } ;
        let result = run {
            r(10)
        } with handler Exc {
            def raise(_k) = 42.0f32
        };
        assertEq(expected = 42.0f32, result)

    @Test
    def testMutualRecursive01(): Unit \ Assert =
        let result = run {
            mutual1(0)
        } with handler Exc {
            def raise(_k) = 42.0f32
        };
        assertEq(expected = 42.0f32, result)

    @Test
    def testMutualRecursive02(): Unit \ Assert =
        let result = run {
            mutual1(1)
        } with handler Exc {
            def raise(_k) = 42.0f32
        };
        assertEq(expected = 42.0f32, result)

    @Test
    def testMutualRecursive03(): Unit \ Assert =
        let result = run {
            mutual1(2)
        } with handler Exc {
            def raise(_k) = 42.0f32
        };
        assertEq(expected = 42.0f32, result)

    @Test
    def testMutualRecursive04(): Unit \ Assert =
        let result = run {
            mutual1(3)
        } with handler Exc {
            def raise(_k) = 42.0f32
        };
        assertEq(expected = 42.0f32, result)

    @Test
    def testMutualRecursive05(): Unit \ Assert =
        let result = run {
            mutual1(10)
        } with handler Exc {
            def raise(_k) = 42.0f32
        };
        assertEq(expected = 42.0f32, result)

    @Test
    def testMutualRecursive06(): Unit \ Assert =
        let result = run {
            mutual1(10)
        } with handler Exc {
            def raise(_k) = 40.0f32
        };
        assertEq(expected = 40.0f32, result)

    def f(): Float32 \ Exc =
         discard Exc.raise();
         bug("unreachable: handler does not resume")

    def mutual1(x: Int32): Float32 \ Exc =
        if (x == 0) f() else { discard mutual2(x - 1); bug("unreachable: handler does not resume") }

    def mutual2(x: Int32): Float32 \ Exc =
        if (x == 0) f() else { discard mutual1(x - 1); bug("unreachable: handler does not resume") }

}
