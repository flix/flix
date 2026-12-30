mod Test.Exp.Struct.Field {

    struct Point[r] {
        x: Int32,
        mut y: Int32
    }

    mod Point {

        use Assert.assertEq

        pub def mk(rc: Region[r], x: Int32, y: Int32): Point[r] \ Write[r] = new Point @ rc { x = x, y = y }

        /// A def may have the same name as a field of the struct.
        pub def x(p: Point[r]): Int32 = p->x

        /// A def may have the same name as a mutable field of the struct.
        pub def y(p: Point[r]): Int32 \ Read[r] = p->y

        @Test
        def testFieldAndDef01(): Unit \ Assert =
            region rc {
                let p = mk(rc, 1, 2);
                assertEq(expected = 1, x(p))
            }

        @Test
        def testFieldAndDef02(): Unit \ Assert =
            region rc {
                let p = mk(rc, 1, 2);
                assertEq(expected = 2, y(p))
            }

        @Test
        def testFieldAndDef03(): Unit \ Assert =
            region rc {
                let p = mk(rc, 1, 2);
                assertEq(expected = 2, x(p) + p->x)
            }

        @Test
        def testFieldAndDef04(): Unit \ Assert =
            region rc {
                let p = mk(rc, 1, 2);
                p->y = y(p) + 40;
                assertEq(expected = 42, y(p))
            }

        @Test
        def testFieldAndLocalVar01(): Unit \ Assert =
            region rc {
                let p = mk(rc, 1, 2);
                let x = 5;
                assertEq(expected = 6, x + p->x)
            }

    }

    mod UseDef {

        use Assert.assertEq
        use Test.Exp.Struct.Field.Point
        use Test.Exp.Struct.Field.Point.x
        use Test.Exp.Struct.Field.Point.{y => getY}

        /// A use of a name that is both a def and a field is a use of the def.
        @Test
        def testUseDef01(): Unit \ Assert =
            region rc {
                let p = Point.mk(rc, 3, 4);
                assertEq(expected = 3, x(p))
            }

        @Test
        def testUseDef02(): Unit \ Assert =
            region rc {
                let p = Point.mk(rc, 3, 4);
                assertEq(expected = 4, getY(p))
            }

    }

    mod Lifted {

        use Assert.assertEq
        use Test.Exp.Struct.Field.Lifted.Lifted.v

        /// The struct is the companion of the enclosing module.
        struct Lifted[r] {
            v: Int32
        }

        pub def mk(rc: Region[r], v: Int32): Lifted[r] \ Write[r] = new Lifted @ rc { v = v }

        pub def get(l: Lifted[r]): Int32 = l->v

        mod Lifted {

            /// A def with the same name as a field of the struct.
            pub def v(): Int32 = 42

            /// The fields are accessible in the module of the same name nested in the companion module.
            pub def get(l: Test.Exp.Struct.Field.Lifted[r]): Int32 = l->v

        }

        @Test
        def testLifted01(): Unit \ Assert =
            region rc {
                assertEq(expected = 7, get(mk(rc, 7)))
            }

        @Test
        def testLifted02(): Unit \ Assert =
            region rc {
                assertEq(expected = 7, Test.Exp.Struct.Field.Lifted.Lifted.get(mk(rc, 7)))
            }

        /// A use of a name that is both a def and a field of the companion is a use of the def.
        @Test
        def testLifted03(): Unit \ Assert =
            assertEq(expected = 42, v())

    }

}
