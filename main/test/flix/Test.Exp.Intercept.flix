mod Test.Exp.Intercept {

    use Assert.assertEq

    ///
    /// An effect family whose operation does not return.
    ///
    eff Halt[i] {
        closed enum Reason[i] {
            case DivByZero
            case UnboundVar(String)
        }
        def halt(r: Reason[i]): Void
    }

    ///
    /// An effect family whose operation returns: a handler may resume.
    ///
    eff Alarm[i] {
        closed enum Signal[i] {
            case OverTemp(Int32)
            case Fire
            case Stall
        }
        def alarm(s: Signal[i]): Int32
    }

    ///
    /// An effect family with payloads of several shapes, whose operation returns `Unit`.
    ///
    eff Warn[i] {
        closed enum Cause[i] {
            case Many(List[String])
            case Pair(Int32, Bool)
            case Maybe(Option[Int32])
        }
        def warn(c: Cause[i]): Unit
    }

    def div(x: Int32, y: Int32): Int32 \ Halt[DivByZero] =
        if (y == 0) Halt.halt(Halt.DivByZero) else x / y

    def lookup(x: String): Int32 \ Halt[UnboundVar] =
        Halt.halt(Halt.UnboundVar(x))

    /// Handles every case by name.
    def handleAll(f: Unit -> a \ Halt[i]): Option[a] =
        intercept Some(f()) with Halt {
            case DivByZero     => None
            case UnboundVar(_) => None
        }

    /// Handles one case and leaves the others.
    def handleOne(f: Unit -> a \ Halt[i]): Option[a] \ Halt[i - DivByZero] =
        intercept Some(f()) with Halt {
            case DivByZero => None
        }

    /// Handles every case with a wildcard.
    def handleAny(f: Unit -> a \ Halt[i]): Option[a] =
        intercept Some(f()) with Halt {
            case _ => None
        }

    /// Handles every case, over an effect variable.
    def describe(f: Unit -> a \ ef): String \ ef - Halt =
        intercept { let _ = f(); "ok" } with Halt {
            case DivByZero     => "division by zero"
            case UnboundVar(x) => "unbound variable ${x}"
        }

    /// Raises every caught value again, by a named clause and by a wildcard clause.
    def reraise(f: Unit -> a \ Halt[i]): a \ Halt[i] =
        intercept f() with Halt {
            case r @ UnboundVar(_) => Halt.halt(r)
            case r                 => Halt.halt(r)
        }

    /// Handles one case, over an effect variable.
    def partial(f: Unit -> a \ ef): Option[a] \ ef - Halt[DivByZero] =
        intercept Some(f()) with Halt {
            case DivByZero => None
        }

    /// The function `f` may raise `DivByZero` and no other case.
    def exclude(f: Unit -> a \ ef - Halt[~DivByZero]): Option[a] \ ef - Halt =
        intercept Some(f()) with Halt {
            case DivByZero => None
        }

    /// Answers two alarms and leaves the third.
    def monitor(f: Unit -> Int32 \ Alarm[i]): Int32 \ Alarm[i - OverTemp - Fire] =
        intercept f() with Alarm {
            case OverTemp(t), k => k(t - 100)
            case Fire, k        => k(1000)
        }

    /// Answers every alarm with `n`.
    def answer(n: Int32, f: Unit -> Int32 \ ef): Int32 \ ef - Alarm =
        intercept f() with Alarm {
            case _, k => k(n)
        }

    /// Resumes twice.
    def twice(f: Unit -> Int32 \ Alarm[i]): Int32 \ Alarm[i - Fire] =
        intercept f() with Alarm {
            case Fire, k => k(1) + k(2)
        }

    /// Does not resume.
    def abandon(f: Unit -> Int32 \ Alarm[i]): Int32 \ Alarm[i - Fire] =
        intercept f() with Alarm {
            case Fire => -1
        }

    /// Returns the value that `f` raises, if any.
    def caught(f: Unit -> Unit \ Halt[UnboundVar]): Option[Halt.Reason[UnboundVar]] =
        intercept { f(); None } with Halt {
            case r @ UnboundVar(_) => Some(r)
        }

    /// Adds up the payloads of the warnings, and resumes after each.
    def weigh(f: Unit -> Unit \ Warn[i]): Int32 =
        intercept { f(); 0 } with Warn {
            case Many(l), k     => List.length(l) + k()
            case Pair(n, _), k  => n + k()
            case Maybe(o), k    => Option.getWithDefault(0, o) + k()
        }

    /// Counts the warnings with two fields, and leaves the others.
    def pairs(f: Unit -> Unit \ Warn[i]): Int32 \ Warn[i - Pair] =
        intercept { f(); 0 } with Warn {
            case Pair(_, b), k => (if (b) 1 else 0) + k()
        }

    def sensors(): Int32 \ Alarm[OverTemp + Fire] =
        Alarm.alarm(Alarm.OverTemp(130)) + Alarm.alarm(Alarm.Fire)

    def stalling(): Int32 \ Alarm[OverTemp + Stall] =
        Alarm.alarm(Alarm.OverTemp(150)) + Alarm.alarm(Alarm.Stall)

    //
    // A handler that names every case.
    //

    @Test
    def handleAll01(): Unit \ Assert =
        assertEq(expected = Some(5), handleAll(() -> div(10, 2)))

    @Test
    def handleAll02(): Unit \ Assert =
        assertEq(expected = None, handleAll(() -> div(10, 0)))

    @Test
    def handleAll03(): Unit \ Assert =
        assertEq(expected = None, handleAll(() -> lookup("x")))

    @Test
    def handleAll04(): Unit \ Assert =
        assertEq(expected = None, handleAll(() -> div(1, 0) + lookup("x")))

    @Test
    def handleAll05(): Unit \ Assert =
        assertEq(expected = Some(42), handleAll(() -> 42))

    //
    // A wildcard clause.
    //

    @Test
    def handleAny01(): Unit \ Assert =
        assertEq(expected = None, handleAny(() -> div(1, 0)))

    @Test
    def handleAny02(): Unit \ Assert =
        assertEq(expected = None, handleAny(() -> lookup("x")))

    @Test
    def handleAny03(): Unit \ Assert =
        assertEq(expected = Some(3), handleAny(() -> div(9, 3)))

    //
    // The payload of a case.
    //

    @Test
    def payload01(): Unit \ Assert =
        assertEq(expected = "unbound variable z", describe(() -> lookup("z")))

    @Test
    def payload02(): Unit \ Assert =
        assertEq(expected = "division by zero", describe(() -> div(1, 0)))

    @Test
    def payload03(): Unit \ Assert =
        assertEq(expected = "ok", describe(() -> div(1, 1)))

    //
    // A handler that leaves a case: the value goes to the next handler.
    //

    @Test
    def forward01(): Unit \ Assert =
        assertEq(expected = None, handleAll(() -> handleOne(() -> lookup("y"))))

    @Test
    def forward02(): Unit \ Assert =
        assertEq(expected = Some(None), handleAll(() -> handleOne(() -> div(1, 0))))

    @Test
    def forward03(): Unit \ Assert =
        assertEq(expected = Some(Some(4)), handleAll(() -> handleOne(() -> div(8, 2))))

    @Test
    def forward04(): Unit \ Assert =
        // The value passes two handlers that do not name its case.
        assertEq(expected = None, handleAll(() -> handleOne(() -> handleOne(() -> lookup("y")))))

    @Test
    def forward05(): Unit \ Assert =
        assertEq(expected = "unbound variable y", describe(() -> handleOne(() -> lookup("y"))))

    //
    // A caught value is raised again.
    //

    @Test
    def reraise01(): Unit \ Assert =
        assertEq(expected = "unbound variable b", describe(() -> reraise(() -> lookup("b"))))

    @Test
    def reraise02(): Unit \ Assert =
        assertEq(expected = "division by zero", describe(() -> reraise(() -> div(1, 0))))

    @Test
    def reraise03(): Unit \ Assert =
        assertEq(expected = "ok", describe(() -> reraise(() -> div(1, 1))))

    //
    // A value of a family is data.
    //

    @Test
    def value01(): Unit \ Assert = {
        let stored = Halt.UnboundVar("stored");
        assertEq(expected = "unbound variable stored", describe(() -> if (true) Halt.halt(stored) else 0))
    }

    @Test
    def value02(): Unit \ Assert = {
        let raise = r -> Halt.halt(r);
        assertEq(expected = "division by zero", describe(() -> if (true) raise(Halt.DivByZero) else 0))
    }

    @Test
    def value03(): Unit \ Assert = {
        // A caught value is kept, and raised later.
        let o = caught(() -> { let _ = lookup("kept"); () });
        assertEq(expected = "unbound variable kept", describe(() -> match o { case Some(r) => Halt.halt(r)  case None => 0 }))
    }

    @Test
    def value04(): Unit \ Assert =
        assertEq(expected = true, Option.isEmpty(caught(() -> ())))

    //
    // Payloads: a list, two fields, an option.
    //

    @Test
    def payload04(): Unit \ Assert =
        assertEq(expected = 17, weigh(() -> { Warn.warn(Warn.Many("a" :: "b" :: Nil)); Warn.warn(Warn.Pair(10, true)); Warn.warn(Warn.Maybe(Some(5))) }))

    @Test
    def payload05(): Unit \ Assert =
        assertEq(expected = 0, weigh(() -> Warn.warn(Warn.Maybe(None))))

    @Test
    def payload06(): Unit \ Assert =
        // The warnings that `pairs` leaves go to `weigh`, which resumes the computation inside `pairs`.
        assertEq(expected = 3, weigh(() -> { let n = pairs(() -> { Warn.warn(Warn.Pair(1, true)); Warn.warn(Warn.Many("a" :: Nil)); Warn.warn(Warn.Pair(2, false)); Warn.warn(Warn.Pair(3, true)) }); Warn.warn(Warn.Many(List.repeat(n, "x"))) }))

    //
    // An effect variable.
    //

    @Test
    def effVar01(): Unit \ Assert =
        assertEq(expected = None, handleAll(() -> partial(() -> lookup("d"))))

    @Test
    def effVar02(): Unit \ Assert =
        assertEq(expected = None, partial(() -> div(1, 0)))

    @Test
    def effVar03(): Unit \ Assert =
        assertEq(expected = Some(2), partial(() -> div(4, 2)))

    @Test
    def effVar04(): Unit \ Assert =
        // The body has another effect, which the handler leaves alone.
        assertEq(expected = None, partial(() -> { assertEq(expected = 1, 1); div(1, 0) }))

    //
    // Exclusion: the argument may raise one case only.
    //

    @Test
    def exclude01(): Unit \ Assert =
        assertEq(expected = None, exclude(() -> div(4, 0)))

    @Test
    def exclude02(): Unit \ Assert =
        assertEq(expected = Some(2), exclude(() -> div(4, 2)))

    //
    // An operation that returns: the handler resumes.
    //

    @Test
    def resume01(): Unit \ Assert =
        assertEq(expected = 1030, monitor(() -> sensors()))

    @Test
    def resume02(): Unit \ Assert =
        // The third alarm passes `monitor`, and the answer of the next handler resumes the computation.
        assertEq(expected = 57, answer(7, () -> monitor(() -> stalling())))

    @Test
    def resume03(): Unit \ Assert =
        assertEq(expected = 21, answer(7, () -> Alarm.alarm(Alarm.Fire) + Alarm.alarm(Alarm.Stall) + Alarm.alarm(Alarm.OverTemp(1))))

    @Test
    def resume04(): Unit \ Assert =
        // The handler resumes twice, and each resumption raises a value that goes to the next handler.
        assertEq(expected = 40, answer(5, () -> twice(() -> 10 * Alarm.alarm(Alarm.Fire) + Alarm.alarm(Alarm.Stall))))

    @Test
    def resume05(): Unit \ Assert =
        assertEq(expected = -1, answer(5, () -> abandon(() -> 10 * Alarm.alarm(Alarm.Fire) + Alarm.alarm(Alarm.Stall))))

    @Test
    def resume06(): Unit \ Assert =
        assertEq(expected = 9, answer(5, () -> abandon(() -> 4 + Alarm.alarm(Alarm.Stall))))

    //
    // Two families: a handler of one leaves the other alone.
    //

    @Test
    def twoFamilies01(): Unit \ Assert =
        assertEq(expected = "unbound variable e", describe(() -> answer(3, () -> Alarm.alarm(Alarm.Stall) + lookup("e"))))

    @Test
    def twoFamilies02(): Unit \ Assert =
        assertEq(expected = -1, answer(3, () -> intercept Alarm.alarm(Alarm.Stall) + div(8, 0) with Halt { case _ => -1 }))

    @Test
    def twoFamilies03(): Unit \ Assert =
        assertEq(expected = 7, answer(3, () -> intercept Alarm.alarm(Alarm.Stall) + div(8, 2) with Halt { case _ => -1 }))

    //
    // A handler inside a handler of the same family.
    //

    @Test
    def nested01(): Unit \ Assert = {
        let inner = () -> intercept lookup("n") with Halt {
            case UnboundVar(x) => String.length(x) + div(1, 0)
        };
        assertEq(expected = "division by zero", describe(inner))
    }

    @Test
    def nested02(): Unit \ Assert = {
        // A clause runs outside its handler: the value it raises is not caught by its own handler.
        let inner = () -> intercept div(1, 0) with Halt {
            case DivByZero => div(2, 0)
        };
        assertEq(expected = None, handleAll(inner))
    }

}
