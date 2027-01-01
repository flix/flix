mod Test.Def.Op {

    use Assert.assertEq

    // Math symbols: infix use desugars to an application of the same name.
    @Test
    def testMathSymbol01(): Unit \ Assert =
        assertEq(expected = "a ⊆ b", "a" ⊆ "b")

    @Test
    def testMathSymbol02(): Unit \ Assert =
        assertEq(expected = "a ⊆ b", "a" `⊆` "b")

    @Test
    def testMathSymbol03(): Unit \ Assert =
        assertEq(expected = "a ⊑ b", "a" `Inner.⊑` "b")

    @Test
    def testMathSymbol04(): Unit \ Assert =
        assertEq(expected = "a × b", "a" × "b")

    // A math symbol can be chained with itself.
    @Test
    def testMathSymbol05(): Unit \ Assert =
        assertEq(expected = "a ⊆ b ⊆ c", "a" ⊆ "b" ⊆ "c")

    // Two different math symbols can be mixed with parentheses.
    @Test
    def testMathSymbol06(): Unit \ Assert =
        assertEq(expected = "a ⊆ b × c", "a" ⊆ ("b" × "c"))

    @Test
    def testAsciiOperator01(): Unit \ Assert =
        assertEq(expected = "a || b", "a" || "b")

    @Test
    def testAsciiOperator02(): Unit \ Assert =
        assertEq(expected = "a && b", "a" && "b")

    @Test
    def testAsciiOperator03(): Unit \ Assert =
        assertEq(expected = "a |= b", "a" |= "b")

    @Test
    def testAsciiOperator04(): Unit \ Assert =
        assertEq(expected = "a || b", "a" `||` "b")

    def ||(x: String, y: String): String = "${x} || ${y}"

    def &&(x: String, y: String): String = "${x} && ${y}"

    def |=(x: String, y: String): String = "${x} |= ${y}"

    def ⊆(x: String, y: String): String = "${x} ⊆ ${y}"

    def ×(x: String, y: String): String = "${x} × ${y}"

    mod Inner {

        pub def ⊑(x: String, y: String): String = "${x} ⊑ ${y}"

    }

}
