mod Test.Eff.Heap {

    import java.lang.Runnable

    use Assert.{assertEq, assertTrue};

    /////////////////////////////////////////////////////////////////////////////
    // Read and Write                                                          //
    /////////////////////////////////////////////////////////////////////////////

    /// A function that only reads its region.
    def sum(a: Array[Int32, r]): Int32 \ Read[r] =
        Array.foldLeft((acc, x) -> acc + x, 0, a)

    /// A function that only writes its region.
    def fill(x: Int32, a: Array[Int32, r]): Unit \ Write[r] =
        Array.put(x, 0, a)

    /// A function that reads and writes its region.
    def bump(a: Array[Int32, r]): Unit \ Read[r] + Write[r] =
        Array.put(Array.get(0, a) + 1, 0, a)

    /// A function that reads one region and writes another.
    def copyFirst(src: Array[Int32, r1], dst: Array[Int32, r2]): Unit \ Read[r1] + Write[r2] =
        Array.put(Array.get(0, src), 0, dst)

    /// A function that reads two regions.
    def sumBoth(a: Array[Int32, r1], b: Array[Int32, r2]): Int32 \ Read[r1] + Read[r2] =
        sum(a) + sum(b)

    /// A function that allocates: allocation is a write.
    def mk(rc: Region[r], x: Int32): Array[Int32, r] \ Write[r] =
        Array#{x} @ rc

    /// A higher-order function: the effect of `f` is an effect variable, not a region.
    def applyTo(f: Array[Int32, r] -> Int32 \ ef, a: Array[Int32, r]): Int32 \ ef =
        f(a)

    @Test
    def testRead01(): Unit \ Assert =
        let result = region rc {
            sum(Array#{1, 2, 3} @ rc)
        };
        assertEq(expected = 6, result)

    @Test
    def testWrite01(): Unit \ Assert =
        let result = region rc {
            let a = Array#{1, 2, 3} @ rc;
            fill(40, a);
            sum(a)
        };
        assertEq(expected = 45, result)

    @Test
    def testReadWrite01(): Unit \ Assert =
        let result = region rc {
            let a = mk(rc, 41);
            bump(a);
            Array.get(0, a)
        };
        assertEq(expected = 42, result)

    @Test
    def testTwoRegions01(): Unit \ Assert =
        let result = region rc1 {
            let src = mk(rc1, 7);
            region rc2 {
                let dst = mk(rc2, 0);
                copyFirst(src, dst);
                sumBoth(src, dst)
            }
        };
        assertEq(expected = 14, result)

    @Test
    def testSameRegion01(): Unit \ Assert =
        // Both region variables are instantiated to the same region.
        let result = region rc {
            let src = mk(rc, 7);
            let dst = mk(rc, 0);
            copyFirst(src, dst);
            sumBoth(src, dst)
        };
        assertEq(expected = 14, result)

    @Test
    def testHigherOrder01(): Unit \ Assert =
        let result = region rc {
            let a = mk(rc, 5);
            applyTo(sum, a) + applyTo(b -> { bump(b); sum(b) }, a)
        };
        assertEq(expected = 11, result)

    /////////////////////////////////////////////////////////////////////////////
    // Purification                                                            //
    /////////////////////////////////////////////////////////////////////////////

    /// The effects of a local region are gone outside its scope.
    def pure01(): Int32 = region rc {
        let a = mk(rc, 1);
        bump(a);
        sum(a)
    }

    /// The effects of the outer region remain.
    def outer01(a: Array[Int32, r]): Int32 \ Read[r] = region rc {
        let b = mk(rc, 1);
        sum(a) + sum(b)
    }

    @Test
    def testPure01(): Unit \ Assert =
        assertEq(expected = 2, pure01())

    @Test
    def testOuter01(): Unit \ Assert =
        let result = region rc {
            outer01(mk(rc, 41))
        };
        assertEq(expected = 42, result)

    @Test
    def testNested01(): Unit \ Assert =
        // The region of the array literal is determined inside the nested scope.
        let result = region rc1 {
            region rc2 {
                let a = Array#{1, 2} @ rc2;
                let b = Array#{} @ rc1;
                Array.length(a) + Array.length(b)
            }
        };
        assertEq(expected = 2, result)

    /////////////////////////////////////////////////////////////////////////////
    // The Global Region                                                       //
    /////////////////////////////////////////////////////////////////////////////

    /// The global heap effects are effects like any other.
    def readGlobal(r: Ref[Int32, Global]): Int32 \ Read[Global] =
        Ref.get(r)

    /// `Static` is another name for `Global`.
    def writeGlobal(x: Int32, r: Ref[Int32, Static]): Unit \ Write[Global] =
        Ref.put(x, r)

    @Test
    def testGlobal01(): Unit \ Assert + IO =
        let r = unsafe Write[Global] as IO { Ref.fresh(Static, 1) };
        unsafe Write[Global] as IO { writeGlobal(42, r) };
        assertEq(expected = 42, unsafe Read[Global] as IO { readGlobal(r) })

    @Test
    def testGlobal02(): Unit \ Assert + IO =
        // The block has the effect `IO`, so `unsafe` only has to remove the heap effects.
        let result = unsafe { Read[Global], Write[Global] } {
            println("testGlobal02");
            let r = Ref.fresh(Static, 20);
            writeGlobal(readGlobal(r) + 1, r);
            readGlobal(r)
        };
        assertEq(expected = 21, result)

    @Test
    def testJavaArray01(): Unit \ Assert =
        // A Java array is in the global region.
        let l = unsafe { Read[Global], IO } { Array.toList("a,b,c".split(",")) };
        assertEq(expected = "a" :: "b" :: "c" :: Nil, l)

    @Test
    def testSpawn01(): Unit \ Assert + IO + Chan + NonDet =
        // A spawned thread may write the global region.
        let r = unsafe Write[Global] as IO { Ref.fresh(Static, 1) };
        let (tx, rx) = Channel.buffered(1);
        region rc {
            unsafe Write[Global] as IO {
                spawn { Ref.put(2, r); Channel.send((), tx) } @ rc
            }
        };
        Channel.recv(rx);
        assertEq(expected = 2, unsafe Read[Global] as IO { Ref.get(r) })

    /////////////////////////////////////////////////////////////////////////////
    // Structs                                                                 //
    /////////////////////////////////////////////////////////////////////////////

    struct Counter[r] {
        name: String,
        mut count: Int32
    }

    mod Counter {
        /// Reading an immutable field is pure.
        pub def name(c: Counter[r]): String = c->name

        /// Reading a mutable field is a read.
        pub def count(c: Counter[r]): Int32 \ Read[r] = c->count

        /// Writing a mutable field is a write.
        pub def reset(c: Counter[r]): Unit \ Write[r] = c->count = 0
    }

    @Test
    def testStruct01(): Unit \ Assert =
        let result = region rc {
            let c = new Counter @ rc { name = "c", count = 5 };
            let before = Counter.count(c);
            Counter.reset(c);
            (Counter.name(c), before, Counter.count(c))
        };
        assertEq(expected = ("c", 5, 0), result)

    /////////////////////////////////////////////////////////////////////////////
    // Methods                                                                 //
    /////////////////////////////////////////////////////////////////////////////

    @Test
    def testMethod01(): Unit \ Assert + IO =
        // A heap effect is not a control effect: a method of an anonymous class may have it.
        let result = region rc {
            let a = mk(rc, 41);
            let r = new Runnable {
                def $run(_this: Runnable): Unit \ Read[rc] + Write[rc] = bump(a)
            };
            r.$run();
            Array.get(0, a)
        };
        assertEq(expected = 42, result)

}
