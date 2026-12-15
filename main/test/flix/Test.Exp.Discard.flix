mod Test.Exp.Discard {

    @CompileTest
    def testBoolDiscard01(): Unit \ IO = unsafe { Read[Global], Write[Global] } as IO {
        let arr = Array#{true} @ Global;
        discard %%ARRAY_LOAD%%(arr, 0)
    }

    @CompileTest
    def testCharDiscard01(): Unit \ IO = unsafe { Read[Global], Write[Global] } as IO {
        let arr = Array#{'q'} @ Global;
        discard %%ARRAY_LOAD%%(arr, 0)
    }

    @CompileTest
    def testFloat32Discard01(): Unit \ IO = unsafe { Read[Global], Write[Global] } as IO {
        let arr = Array#{32.0f32} @ Global;
        discard %%ARRAY_LOAD%%(arr, 0)
    }

    @CompileTest
    def testFloat64Discard01(): Unit \ IO = unsafe { Read[Global], Write[Global] } as IO {
        let arr = Array#{64.0f64} @ Global;
        discard %%ARRAY_LOAD%%(arr, 0)
    }

    @CompileTest
    def testBigDecimalDiscard01(): Unit \ IO = unsafe { Read[Global], Write[Global] } as IO {
        let arr = Array#{9999999.0ff} @ Global;
        discard %%ARRAY_LOAD%%(arr, 0)
    }

    @CompileTest
    def testInt8Discard01(): Unit \ IO = unsafe { Read[Global], Write[Global] } as IO {
        let arr = Array#{8i8} @ Global;
        discard %%ARRAY_LOAD%%(arr, 0)
    }

    @CompileTest
    def testInt16Discard01(): Unit \ IO = unsafe { Read[Global], Write[Global] } as IO {
        let arr = Array#{16i16} @ Global;
        discard %%ARRAY_LOAD%%(arr, 0)
    }

    @CompileTest
    def testInt32Discard01(): Unit \ IO = unsafe { Read[Global], Write[Global] } as IO {
        let arr = Array#{32i32} @ Global;
        discard %%ARRAY_LOAD%%(arr, 0)
    }

    @CompileTest
    def testInt64Discard01(): Unit \ IO = unsafe { Read[Global], Write[Global] } as IO {
        let arr = Array#{64i64} @ Global;
        discard %%ARRAY_LOAD%%(arr, 0)
    }

    @CompileTest
    def testBigIntDiscard01(): Unit \ IO = unsafe { Read[Global], Write[Global] } as IO {
        let arr = Array#{9999999ii} @ Global;
        discard %%ARRAY_LOAD%%(arr, 0)
    }

    @CompileTest
    def testStringDiscard01(): Unit \ IO = unsafe { Read[Global], Write[Global] } as IO {
        let arr = Array#{"cool string"} @ Global;
        discard %%ARRAY_LOAD%%(arr, 0)
    }

    @CompileTest
    def testArrayOfIntDiscard01(): Unit \ IO = unsafe { Read[Global], Write[Global] } as IO {
        let arr = Array#{Array#{2} @ Global} @ Global;
        discard %%ARRAY_LOAD%%(arr, 0)
    }

    @CompileTest
    def testArrayOfStringDiscard01(): Unit \ IO = unsafe { Read[Global], Write[Global] } as IO {
        let arr = Array#{Array#{"cool string"} @ Global} @ Global;
        discard %%ARRAY_LOAD%%(arr, 0)
    }

    @CompileTest
    def testTupleDiscard01(): Unit \ IO = unsafe { Read[Global], Write[Global] } as IO {
        let arr = Array#{("fst", "snd")} @ Global;
        discard %%ARRAY_LOAD%%(arr, 0)
    }

    enum Enum {
        case Data(Int32)
    }

    @CompileTest
    def testEnumDiscard01(): Unit \ IO = unsafe { Read[Global], Write[Global] } as IO {
        let arr = Array#{Enum.Data(32)} @ Global;
        discard %%ARRAY_LOAD%%(arr, 0)
    }

    pub enum Poly[a, b] {
            case None,
            case This(a)
            case That(b)
            case Both(a, b)
        }

    @CompileTest
    def testPolyDiscard01(): Unit \ IO = unsafe { Read[Global], Write[Global] } as IO {
        let arr = Array#{Poly.That("hello")} @ Global;
        discard %%ARRAY_LOAD%%(arr, 0)
    }

    @CompileTest
    def testBuilderDiscard01(): Bool = region rc {
        let counter = Ref.fresh(rc, 0);
        def increaseBy(i, c) = {
            Ref.put(Ref.get(c) + i, c);
            c
        };
        discard counter |> increaseBy(2) |> increaseBy(5);
        Ref.get(counter) == 7
    }

}
