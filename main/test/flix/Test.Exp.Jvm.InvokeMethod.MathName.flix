mod Test.Exp.Jvm.InvokeMethod.MathName {

    use Assert.assertEq

    // A math name can name a local variable, and a method can be called on it.
    @Test
    def testInvokeMethodMathName01(): Unit \ Assert =
        let ∆ = "abc";
        assertEq(expected = 3, ∆.length())

    @Test
    def testInvokeMethodMathName02(): Unit \ Assert =
        let ∆ = "abc";
        assertEq(expected = 2, ∆.substring(1).length())

    @Test
    def testInvokeMethodMathName03(): Unit \ Assert =
        assertEq(expected = 3, length("abc"))

    def length(∇: String): Int32 = ∇.length()

}
