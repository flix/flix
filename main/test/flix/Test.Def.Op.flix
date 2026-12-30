mod Test.Def.Op {

    use Assert.assertEq

    // Math-name operators: infix use desugars to an application of the same name.
    @Test
    def testUserOpMath01(): Unit \ Assert =
        assertEq(expected = "a ⊆ b", "a" ⊆ "b")

    @Test
    def testUserOpMath02(): Unit \ Assert =
        assertEq(expected = "a ⊆ b", "a" `⊆` "b")

    @Test
    def testUserOpMath03(): Unit \ Assert =
        assertEq(expected = "a ⊑ b", "a" `Inner.⊑` "b")

    @Test
    def testUserOpMath04(): Unit \ Assert =
        assertEq(expected = "a × b", "a" × "b")

    // A math name can be chained with itself.
    @Test
    def testUserOpMath05(): Unit \ Assert =
        assertEq(expected = "a ⊆ b ⊆ c", "a" ⊆ "b" ⊆ "c")

    // Two different math names can be mixed with parentheses.
    @Test
    def testUserOpMath06(): Unit \ Assert =
        assertEq(expected = "a ⊆ b × c", "a" ⊆ ("b" × "c"))

    @Test
    def testUserOp01(): Unit \ Assert =
        assertEq(expected = "a || b", "a" || "b")

    @Test
    def testUserOp02(): Unit \ Assert =
        assertEq(expected = "a && b", "a" && "b")

    @Test
    def testUserOp03(): Unit \ Assert =
        assertEq(expected = "a |= b", "a" |= "b")

    @Test
    def testUserOp04(): Unit \ Assert =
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
