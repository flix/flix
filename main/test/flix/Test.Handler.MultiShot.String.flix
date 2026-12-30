mod Test.Handler.MultiShot.String {

    use Assert.{assertEq, assertTrue};

    eff AskTell {
        def askTell(x: String): String
    }

    @Test
    def testLinear01(): Unit \ Assert =
        def f1() = AskTell.askTell("a");
        let result = run {
            f1()
        } with handler AskTell {
            def askTell(x, k) = next(k(next(k(next(x)))))
        };
        assertEq(expected = "b", result)

    @Test
    def testLinear02(): Unit \ Assert =
        def f1() = AskTell.askTell("a");
        def f2() = f1();
        let result = run {
            f2()
        } with handler AskTell {
            def askTell(x, k) = next(k(next(k(next(x)))))
        };
        assertEq(expected = "b", result)

    @Test
    def testLinear03(): Unit \ Assert =
        def f1() = AskTell.askTell("a");
        def f2() = f1();
        def f3() = f2();
        let result = run {
            f3()
        } with handler AskTell {
            def askTell(x, k) = next(k(next(k(next(x)))))
        };
        assertEq(expected = "b", result)

    @Test
    def testRecursiveLetRec01(): Unit \ Assert =
        def f() = AskTell.askTell("a");
        def r(x) = if (x == 0) f() else r(x - 1);
        let result = run {
            r(0)
        } with handler AskTell {
            def askTell(x, k) = next(k(next(k(next(x)))))
        };
        assertEq(expected = "b", result)

    @Test
    def testRecursiveLetRec02(): Unit \ Assert =
        def f() = AskTell.askTell("a");
        def r(x) = if (x == 0) f() else r(x - 1);
        let result = run {
            r(1)
        } with handler AskTell {
            def askTell(x, k) = next(k(next(k(next(x)))))
        };
        assertEq(expected = "b", result)

    @Test
    def testRecursiveLetRec03(): Unit \ Assert =
        def f1() = AskTell.askTell("a");
        def r(x) = if (x == 0) f1() else r(x - 1);
        let result = run {
            r(10)
        } with handler AskTell {
            def askTell(x, k) = next(k(next(k(next(x)))))
        };
        assertEq(expected = "b", result)

    @Test
    def testMutualRecursive01(): Unit \ Assert =
        let result = run {
            mutual1(0)
        } with handler AskTell {
            def askTell(x, k) = next(k(next(k(next(x)))))
        };
        assertEq(expected = "b", result)

    @Test
    def testMutualRecursive02(): Unit \ Assert =
        let result = run {
            mutual1(1)
        } with handler AskTell {
            def askTell(x, k) = next(k(next(k(next(x)))))
        };
        assertEq(expected = "b", result)

    @Test
    def testMutualRecursive03(): Unit \ Assert =
        let result = run {
            mutual1(2)
        } with handler AskTell {
            def askTell(x, k) = next(k(next(k(next(x)))))
        };
        assertEq(expected = "b", result)

    @Test
    def testMutualRecursive04(): Unit \ Assert =
        let result = run {
            mutual1(3)
        } with handler AskTell {
            def askTell(x, k) = next(k(next(k(next(x)))))
        };
        assertEq(expected = "b", result)

    @Test
    def testMutualRecursive05(): Unit \ Assert =
        let result = run {
            mutual1(10)
        } with handler AskTell {
            def askTell(x, k) = next(k(next(k(next(x)))))
        };
        assertEq(expected = "b", result)

    def f(): String \ AskTell = AskTell.askTell("a")

    def mutual1(x: Int32): String \ AskTell =
        if (x == 0) f() else mutual2(x - 1)

    def mutual2(x: Int32): String \ AskTell =
        if (x == 0) f() else mutual1(x - 1)

    def next(c: String): String = match c {
        case "a" => "b"
        case "b" => "a"
        case _   => bug!("unreachable")
    }

}
