mod TestLogger {
    use Sys.Console
    use Assert.assertEq
    use Logger.{log, info, fatal, warn, trace, debug, Severity, runWithStdOut}

    /////////////////////////////////////////////////////////////////////////////
    // Console                                                                 //
    /////////////////////////////////////////////////////////////////////////////

    // Tests the log operation directly
    @Test
    def runWithConsole01(): Unit \ Assert = 
        let m = RichString.fromString("Testing a simple string");
        let s = Severity.Fatal;
        let res = run {
            Logger.log(s, m);
            ""
        } with runWithStdOut
        with consoleHandlerStub;
        let expected = "${RichString.toString(RichString.bold(RichString.red("[Fatal]")))} Testing a simple string";
        Assert.assertEq(expected="Logging to Console: " + expected, res)

    /////////////////////////////////////////////////////////////////////////////
    // List                                                                    //
    /////////////////////////////////////////////////////////////////////////////

    @Test
    def testRunWithList01(): Unit \ Assert =
        let (_, list) = run {
            Logger.fatal("A fatal error has occured")
        } with Logger.runWithList;
        let expected = List#{(Severity.Fatal, RichString.fromString("A fatal error has occured"))};
        assertEq(expected = expected, list)

    @Test
    def testRunWithList02(): Unit \ Assert =
        let (_, list) = run {
            Logger.fatal("A fatal error has occured");
            Logger.info("An info line")
        } with Logger.runWithList;
        let expected = List#{
            (Severity.Fatal, RichString.fromString("A fatal error has occured")),
            (Severity.Info, RichString.fromString("An info line"))
        };
        assertEq(expected = expected, list)

    @Test
    def testRunWithList03(): Unit \ Assert =
        let (stdRes, _list) = run {
            Logger.fatal("A fatal error has occured");
            5
        } with Logger.runWithList;
        assertEq(expected = 5, stdRes)

    /////////////////////////////////////////////////////////////////////////////
    // Helpers                                                                 //
    /////////////////////////////////////////////////////////////////////////////

    def consoleHandlerStub(g: Unit -> String \ ef): String \ (ef - Console) = 
        run {
            g()
        } with handler Console {
            def writeLine(s, k) = {
                let res = "Logging to Console: " + s + k();
                res
            }
            def readln(_) = bug!("unreachable")
            def write(_, _) = bug!("unreachable")
            def writeErr(_, _) = bug!("unreachable")
            def writeErrLine(_, _) = bug!("unreachable")
        }
}
