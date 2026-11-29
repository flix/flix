mod Test.Exp.Tag.Simple {

    enum A {
        case OfUnit(Unit)
        case OfBool(Bool)
        case OfChar(Char)
        case OfFloat32(Float32)
        case OfFloat64(Float64)
        case OfBigDecimal(BigDecimal)
        case OfInt8(Int8)
        case OfInt16(Int16)
        case OfInt32(Int32)
        case OfInt64(Int64)
        case OfBigInt(BigInt)
        case OfString(String)
        case OfArrayOfInt(Array[Int32, Global])
        case OfArrayOfString(Array[String, Global])
        case OfTuple(Bool, Char, String)
        case OfRecord({a = Int32}, {b = Char})
        case OfRecordOfTuple({a = ({b = Int32}, {c = Char})})
    }

    @CompileTest
    def testUnitTag01(): A = A.OfUnit(())

    @CompileTest
    def testUnitTag02(): A = Test.Exp.Tag.Simple.A.OfUnit(())

    @CompileTest
    def testBoolTag01(): A = A.OfBool(true)

    @CompileTest
    def testBoolTag02(): A = Test.Exp.Tag.Simple.A.OfBool(true)

    @CompileTest
    def testCharTag01(): A = A.OfChar('a')

    @CompileTest
    def testCharTag02(): A = Test.Exp.Tag.Simple.A.OfChar('a')

    @CompileTest
    def testFloat32Tag01(): A = A.OfFloat32(21.42f32)

    @CompileTest
    def testFloat32Tag02(): A = Test.Exp.Tag.Simple.A.OfFloat32(21.42f32)

    @CompileTest
    def testFloat64Tag01(): A = A.OfFloat64(21.42f64)

    @CompileTest
    def testFloat64Tag02(): A = Test.Exp.Tag.Simple.A.OfFloat64(21.42f64)

    @CompileTest
    def testBigDecimalTag01(): A = A.OfBigDecimal(21.42ff)

    @CompileTest
    def testBigDecimalTag02(): A = Test.Exp.Tag.Simple.A.OfBigDecimal(21.42ff)

    @CompileTest
    def testInt8Tag01(): A = A.OfInt8(42i8)

    @CompileTest
    def testInt8Tag02(): A = Test.Exp.Tag.Simple.A.OfInt8(42i8)

    @CompileTest
    def testInt16Tag01(): A = A.OfInt16(42i16)

    @CompileTest
    def testInt16Tag02(): A = Test.Exp.Tag.Simple.A.OfInt16(42i16)

    @CompileTest
    def testInt32Tag01(): A = A.OfInt32(42i32)

    @CompileTest
    def testInt32Tag02(): A = Test.Exp.Tag.Simple.A.OfInt32(42i32)

    @CompileTest
    def testInt64Tag01(): A = A.OfInt64(42i64)

    @CompileTest
    def testInt64Tag02(): A = Test.Exp.Tag.Simple.A.OfInt64(42i64)

    @CompileTest
    def testBigIntTag01(): A = A.OfBigInt(42ii)

    @CompileTest
    def testBigIntTag02(): A = Test.Exp.Tag.Simple.A.OfBigInt(42ii)

    @CompileTest
    def testStringTag01(): A = A.OfString("Hello World!")

    @CompileTest
    def testStringTag02(): A = Test.Exp.Tag.Simple.A.OfString("Hello World!")

    @CompileTest
    def testArrayOfIntTag01(): A \ IO = unsafe Write[Global] as IO { A.OfArrayOfInt(Array#{1, 2, 3} @ Static) }

    @CompileTest
    def testArrayOfIntTag02(): A \ IO = unsafe Write[Global] as IO { Test.Exp.Tag.Simple.A.OfArrayOfInt(Array#{1, 2, 3} @ Static) }


    @CompileTest
    def testArrayOfStringTag01(): A \ IO = unsafe Write[Global] as IO { A.OfArrayOfString(Array#{"a", "b", "c"} @ Static) }

    @CompileTest
    def testArrayOfStringTag02(): A \ IO = unsafe Write[Global] as IO { Test.Exp.Tag.Simple.A.OfArrayOfString(Array#{"a", "b", "c"} @ Static) }

    @CompileTest
    def testTupleTag01(): A = A.OfTuple(true, 'a', "Hello World!")

    @CompileTest
    def testTupleTag02(): A = Test.Exp.Tag.Simple.A.OfTuple(true, 'a', "Hello World!")

    @CompileTest
    def testRecordTag01(): A = A.OfRecord(a = 123, b = 'x')

    @CompileTest
    def testRecordOfTupleTag01(): A = A.OfRecordOfTuple(a = (b = 123, c = 'x'))

    pub enum Suit {
        case Hearts, Diamonds, Clubs, Spades
    }

    pub enum Rank {
        case N(Int32), Jack, Queen, King, Ace
    }

    pub enum Card {
        case Card(Suit, Rank)
    }

    @CompileTest
    def testNestedTag01(): Card = Card.Card(Suit.Hearts, Rank.N(5))

    @CompileTest
    def testNestedTag02(): Card = Test.Exp.Tag.Simple.Card.Card(Test.Exp.Tag.Simple.Suit.Hearts, Test.Exp.Tag.Simple.Rank.N(5))

    pub enum Poly[a, b] {
        case None,
        case This(a)
        case That(b)
        case Both(a, b)
    }

    @CompileTest
    def testPolyTag01(): Poly[Int32, String] = Poly.None

    @CompileTest
    def testPolyTag02(): Poly[Int32, String] = Test.Exp.Tag.Simple.Poly.None

    @CompileTest
    def testPolyTag03(): Poly[Int32, String] = Poly.This(123)

    @CompileTest
    def testPolyTag04(): Poly[Int32, String] = Test.Exp.Tag.Simple.Poly.This(123)

    @CompileTest
    def testPolyTag05(): Poly[Int32, String] = Poly.That("Hello World!")

    @CompileTest
    def testPolyTag06(): Poly[Int32, String] = Test.Exp.Tag.Simple.Poly.That("Hello World!")

    @CompileTest
    def testPolyTag07(): Poly[Int32, String] = Poly.Both(123, "Hello World!")

    @CompileTest
    def testPolyTag08(): Poly[Int32, String] = Test.Exp.Tag.Simple.Poly.Both(123, "Hello World!")

    @CompileTest
    def testTopLevelTag01(): Option[Int32] = Some(1)

    @CompileTest
    def testTopLevelTag02(): Option[Int32] = Option.Some(1)

    // Local version of List to make sure that this is used instead of top level
    enum List {
        case Cons(String)
    }

    @CompileTest
    def testTopLevelTag03(): List = List.Cons("Foo")

}
