mod TestBool {

    use Assert.{assertEq, assertTrue};
    import java.lang.Boolean

    @Test
    def runIf01(): Unit \ {IO, Assert} =
        assertEq(expected = (), Bool.runIf(_ -> println("Hello, World!")) (true))

    @Test
    def runIf02(): Unit \ {IO, Assert} =
        assertEq(expected = (), Bool.runIf(_ -> println("Hello, World!")) (false))

    @Test
    def runIf03(): Unit \ Assert =
        assertEq(expected = (), Bool.runIf(_ -> ()) (true))

    @Test
    def runIf04(): Unit \ Assert =
        assertEq(expected = (), Bool.runIf(_ -> ()) (false))

    /////////////////////////////////////////////////////////////////////////////
    // booleanValue                                                            //
    /////////////////////////////////////////////////////////////////////////////

    @Test
    def booleanValue01(): Unit \ Assert =
        assertEq(expected = true, Bool.booleanValue(Boolean.valueOf(true)))

    @Test
    def booleanValue02(): Unit \ Assert =
        assertEq(expected = false, Bool.booleanValue(Boolean.valueOf(false)))

    /////////////////////////////////////////////////////////////////////////////
    // valueOf                                                                 //
    /////////////////////////////////////////////////////////////////////////////

    @Test
    def valueOf01(): Unit \ Assert =
        assertTrue(Bool.valueOf(true).equals(Boolean.valueOf(true)))

    @Test
    def valueOf02(): Unit \ Assert =
        assertTrue(Bool.valueOf(false).equals(Boolean.valueOf(false)))

}
