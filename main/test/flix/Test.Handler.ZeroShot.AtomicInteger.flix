mod Test.Handler.ZeroShot.AtomicInteger {

    use Assert.{assertEq, assertTrue};

    import java.util.concurrent.atomic.AtomicInteger

    def newAtomicInteger(n: Int32): AtomicInteger =
        unsafe IO { new AtomicInteger(n) }

    def toInt(n: AtomicInteger): Int32 =
        unsafe IO { n.intValue() }

    eff Exc {
        def raise(): AtomicInteger
    }

    @Test
    def testLinear01(): Unit \ Assert =
        def f1() = Exc.raise();
        let result = run {
            f1()
        } with handler Exc {
            def raise(_k) = newAtomicInteger(42)
        };
        assertEq(expected = toInt(newAtomicInteger(42)), toInt(result))

    @Test
    def testLinear02(): Unit \ Assert =
        def f1() = Exc.raise();
        def f2() = { discard f1(); bug("unreachable: handler does not resume") };
        let result = run {
            f2()
        } with handler Exc {
            def raise(_k) = newAtomicInteger(42)
        };
        assertEq(expected = toInt(newAtomicInteger(42)), toInt(result))

    @Test
    def testLinear03(): Unit \ Assert =
        def f1() = Exc.raise();
        def f2() = { discard f1(); bug("unreachable: handler does not resume") };
        def f3() = { discard f2(); bug("unreachable: handler does not resume") };
        let result = run {
            f3()
        } with handler Exc {
            def raise(_k) = newAtomicInteger(42)
        };
        assertEq(expected = toInt(newAtomicInteger(42)), toInt(result))

    @Test
    def testRecursiveLetRec01(): Unit \ Assert =
        def f() = Exc.raise();
        def r(x) = if (x == 0) f() else { discard r(x - 1); bug("unreachable: handler does not resume") } ;
        let result = run {
            r(0)
        } with handler Exc {
            def raise(_k) = newAtomicInteger(42)
        };
        assertEq(expected = toInt(newAtomicInteger(42)), toInt(result))

    @Test
    def testRecursiveLetRec02(): Unit \ Assert =
        def f() = Exc.raise();
        def r(x) = if (x == 0) f() else { discard r(x - 1); bug("unreachable: handler does not resume") } ;
        let result = run {
            r(1)
        } with handler Exc {
            def raise(_k) = newAtomicInteger(42)
        };
        assertEq(expected = toInt(newAtomicInteger(42)), toInt(result))

    @Test
    def testRecursiveLetRec03(): Unit \ Assert =
        def f() = Exc.raise();
        def r(x) = if (x == 0) f() else { discard r(x - 1); bug("unreachable: handler does not resume") } ;
        let result = run {
            r(10)
        } with handler Exc {
            def raise(_k) = newAtomicInteger(42)
        };
        assertEq(expected = toInt(newAtomicInteger(42)), toInt(result))

    @Test
    def testMutualRecursive01(): Unit \ Assert =
        let result = run {
            mutual1(0)
        } with handler Exc {
            def raise(_k) = newAtomicInteger(42)
        };
        assertEq(expected = toInt(newAtomicInteger(42)), toInt(result))

    @Test
    def testMutualRecursive02(): Unit \ Assert =
        let result = run {
            mutual1(1)
        } with handler Exc {
            def raise(_k) = newAtomicInteger(42)
        };
        assertEq(expected = toInt(newAtomicInteger(42)), toInt(result))

    @Test
    def testMutualRecursive03(): Unit \ Assert =
        let result = run {
            mutual1(2)
        } with handler Exc {
            def raise(_k) = newAtomicInteger(42)
        };
        assertEq(expected = toInt(newAtomicInteger(42)), toInt(result))

    @Test
    def testMutualRecursive04(): Unit \ Assert =
        let result = run {
            mutual1(3)
        } with handler Exc {
            def raise(_k) = newAtomicInteger(42)
        };
        assertEq(expected = toInt(newAtomicInteger(42)), toInt(result))

    @Test
    def testMutualRecursive05(): Unit \ Assert =
        let result = run {
            mutual1(10)
        } with handler Exc {
            def raise(_k) = newAtomicInteger(42)
        };
        assertEq(expected = toInt(newAtomicInteger(42)), toInt(result))

    @Test
    def testMutualRecursive06(): Unit \ Assert =
        let result = run {
            mutual1(10)
        } with handler Exc {
            def raise(_k) = newAtomicInteger(40)
        };
        assertEq(expected = toInt(newAtomicInteger(40)), toInt(result))

    def f(): AtomicInteger \ Exc =
         discard Exc.raise();
         bug("unreachable: handler does not resume")

    def mutual1(x: Int32): AtomicInteger \ Exc =
        if (x == 0) f() else { discard mutual2(x - 1); bug("unreachable: handler does not resume") }

    def mutual2(x: Int32): AtomicInteger \ Exc =
        if (x == 0) f() else { discard mutual1(x - 1); bug("unreachable: handler does not resume") }

}
