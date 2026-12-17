mod Test.Dec.Val {

    pub val unitVal: Unit = ()

    pub val boolVal: Bool = true

    pub val charVal: Char = 'a'

    pub val float32Val: Float32 = 1.0f32

    pub val float64Val: Float64 = 1.0f64

    pub val bigDecimalVal: BigDecimal = 1.0ff

    pub val int8Val: Int8 = 1i8

    pub val int16Val: Int16 = 1i16

    pub val int32Val: Int32 = 1i32

    pub val int64Val: Int64 = 1i64

    pub val bigIntVal: BigInt = 1ii

    pub val stringVal: String = "hello"

    pub val listVal: List[Int32] = List.Nil

    pub val optionVal: Option[Int32] = None

    pub val tupleVal: (Int32, String) = (1, "hello")

    pub enum Color {
        case Red
        case Green
        case Blue
    }

    pub val colorVal: Color = Color.Red

}
