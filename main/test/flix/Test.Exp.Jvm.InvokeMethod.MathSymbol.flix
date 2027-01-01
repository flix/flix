mod Test.Exp.Jvm.InvokeMethod.MathSymbol {

    use Assert.assertEq

    // A math symbol can name a local variable, and a method can be called on it.
    @Test
    def testInvokeMethodMathSymbol01(): Unit \ Assert =
        let ∆ = "abc";
        assertEq(expected = 3, ∆.length())

    @Test
    def testInvokeMethodMathSymbol02(): Unit \ Assert =
        let ∆ = "abc";
        assertEq(expected = 2, ∆.substring(1).length())

    @Test
    def testInvokeMethodMathSymbol03(): Unit \ Assert =
        assertEq(expected = 3, length("abc"))

    def length(∇: String): Int32 = ∇.length()

}
