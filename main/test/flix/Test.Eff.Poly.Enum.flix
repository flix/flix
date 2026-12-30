mod Test.Eff.Poly.Enum {

    use Assert.assertEq

    eff AskTell[t] {
        def askTell(x: t): t
    }

    eff State[s] {
        def get(): s
        def put(x: s): Unit
    }

    eff Result[e, a] {
        def fail(error: e): a
    }

    def fail(): Option[Int32] \ Result[String, Option[Int32]] =
        Result.fail("boom")

    @Test
    def testAskTellZeroShot(): Unit \ Assert =
        let result = run AskTell.askTell(Some(42)) with handler AskTell {
            def askTell(x, _k) = if (x == Some(42)) Some(43) else None
        };
        assertEq(expected = Some(43), result)

    @Test
    def testAskTellOneShot(): Unit \ Assert =
        let result = run AskTell.askTell(Some(42)) with handler AskTell {
            def askTell(x, k) = if (x == Some(42)) k(Some(43)) else k(None)
        };
        assertEq(expected = Some(43), result)

    @Test
    def testAskTellMultiShot(): Unit \ Assert =
        let result = run AskTell.askTell(Some(42)) with handler AskTell {
            def askTell(x, k) =
                if (x == Some(42)) {
                    discard k(Some(43));
                    k(Some(44))
                } else k(None)
        };
        assertEq(expected = Some(44), result)

    @Test
    def testStateZeroShot(): Unit \ Assert =
        let result = run {
            State.put(Some(42));
            State.get()
        } with handler State {
            def get(k) = k(Some(43))
            def put(x, _k) = if (x == Some(42)) Some(43) else None
        };
        assertEq(expected = Some(43), result)

    @Test
    def testStateOneShot(): Unit \ Assert =
        let result = run {
            State.put(Some(42));
            State.get()
        } with handler State {
            def get(k) = k(Some(43))
            def put(x, k) = if (x == Some(42)) k(()) else None
        };
        assertEq(expected = Some(43), result)

    @Test
    def testStateMultiShot(): Unit \ Assert =
        let result = run {
            State.put(Some(42));
            State.get()
        } with handler State {
            def get(k) = k(Some(43))
            def put(x, k) =
                if (x == Some(42)) {
                    discard k(());
                    k(())
                } else None
        };
        assertEq(expected = Some(43), result)

    @Test
    def testResultZeroShot(): Unit \ Assert =
        let result = run fail() with handler Result {
            def fail(error, _k) = if (error == "boom") Some(43) else None
        };
        assertEq(expected = Some(43), result)

    @Test
    def testResultOneShot(): Unit \ Assert =
        let result = run fail() with handler Result {
            def fail(error, k) = if (error == "boom") k(Some(43)) else k(None)
        };
        assertEq(expected = Some(43), result)

    @Test
    def testResultMultiShot(): Unit \ Assert =
        let result = run fail() with handler Result {
            def fail(error, k) =
                if (error == "boom") {
                    discard k(Some(43));
                    k(Some(44))
                } else k(None)
        };
        assertEq(expected = Some(44), result)

    def askTwice(x: t): t \ AskTell[t] =
        AskTell.askTell(AskTell.askTell(x))

    def replace(next: s): (s, s) \ State[s] = {
        let previous = State.get();
        State.put(next);
        let current = State.get();
        (previous, current)
    }

    def failWith(error: e): a \ Result[e, a] =
        Result.fail(error)

    def runState(initial: s, f: Unit -> a \ State[s]): a =
        region r {
            let cell = Ref.fresh(r, initial);
            run f() with handler State {
                def get(k) = k(Ref.get(cell))
                def put(value, k) = {
                    Ref.put(value, cell);
                    k(())
                }
            }
        }

    def runResult(value: a, f: Unit -> b \ Result[e, a]): b =
        run f() with handler Result {
            def fail(_error, k) = k(value)
        }

    def useBoth(x: a, y: b): (a, b) \ AskTell[a] + State[b] = {
        let x1 = AskTell.askTell(x);
        State.put(y);
        let y1 = State.get();
        (x1, y1)
    }

    @Test
    def testAskTellPolymorphic(): Unit \ Assert =
        let result = run askTwice(Some(42)) with handler AskTell {
            def askTell(x, k) =
                if (x == Some(42)) k(Some(43))
                else if (x == Some(43)) k(Some(44))
                else k(None)
        };
        assertEq(expected = Some(44), result)

    @Test
    def testStatePolymorphic(): Unit \ Assert =
        let result = runState(Some(42), () -> replace(Some(43)));
        assertEq(expected = (Some(42), Some(43)), result)

    @Test
    def testResultPolymorphic(): Unit \ Assert =
        let result = runResult(Some(43), () -> failWith("boom"));
        assertEq(expected = Some(43), result)

    @Test
    def testMultipleEffects(): Unit \ Assert =
        let result = run useBoth(Some(42), "before") with handler AskTell {
            def askTell(x, k) = if (x == Some(42)) k(Some(43)) else bug!("unreachable")
        } with handler State {
            def get(k) = k("after")
            def put(x, k) = if (x == "before") k(()) else bug!("unreachable")
        };
        assertEq(expected = (Some(43), "after"), result)

}
