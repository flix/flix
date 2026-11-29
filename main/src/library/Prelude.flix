import java.lang.System
import java.lang.IndexOutOfBoundsException
import java.lang.RuntimeException

///
/// The region of global lifetime.
///
/// A type alias for `IO` used while we transition to a proper `Global` region.
///
pub type alias Global = IO

///
/// Static is the former name of the `Global` region.
///
pub type alias Static = Global

///
/// The effect of reading from the region `r`.
///
/// A type alias for `r` used while we transition to a proper `Read` effect.
///
pub type alias Read[r: Region] = r

///
/// The effect of writing to the region `r`.
///
/// A type alias for `r` used while we transition to a proper `Write` effect.
///
pub type alias Write[r: Region] = r

///
/// Type of proxies that carry type information where a witness is not available.
///
pub enum Proxy[_: Type] {
    case Proxy
}

///
/// Type of proxies that carry effect information where a witness is not available.
///
pub enum ProxyEff[_: Eff] {
    case Proxy
}

///
/// Type of proxies that carry type-level Boolean information where a witness is not available.
///
pub enum ProxyBool[_: Bool] {
    case Proxy
}

///
/// Effect for operations on channels in the global region.
///
/// The `Chan` effect is uninterpretable which means that it cannot be handled.
///
pub eff Chan

///
/// Effect for actions not described by any other effect.
///
/// The `IO` effect is uninterpretable which means that it cannot be handled.
///
pub eff IO

///
/// Effect for non-deterministic actions.
///
/// The `NonDet` effect is uninterpretable which means that it cannot be handled.
///
pub eff NonDet

///
/// The pure identity function.
///
pub def identity(x: a): a = x

///
/// The identity function, automatically casting to the required effect.
///
pub def eidentity(x: a): a \ ef = checked_ecast(x)

///
/// The constant function.
///
pub def constant(x: a): b -> a \ ef = _ -> x

///
/// Returns the function `f` with input arguments swapped.
/// That is, given the function `f: (a, b) -> c`, returns a function `(b, a) -> c`
///
pub def flip(f: (a, b) -> c \ ef): (b, a) -> c \ ef = (x, y) -> f(y, x)

///
/// Partially applying this function in the form ``f `on` g`` lifts the binary function `f` to work on
/// inputs transformed by `g`.
///
pub def on(f: (b, b) -> c \ ef1, g: a -> b \ ef2, x: a, y: a): c \ { ef1, ef2 } = f(g(x), g(y))

///
/// Returns the first component of `t`.
///
pub def fst(p: (a, b)): a =
    let (x, _) = p;
    x

///
/// Returns the second component of `t`.
///
pub def snd(p: (a, b)): b =
    let (_, y) = p;
    y

///
/// Returns the pair `p` with the components swapped.
/// That is, returns `(y, x)` if `p = (x, y)`.
///
pub def swap(p: (a, b)): (b, a) =
    let (x, y) = p;
    (y, x)

///
/// Forwards function composition. Applies the function on the left first.
///
/// Given the functions `f: a -> b` and `g: b -> c` returns a function `a -> c`
///
pub def >>(f: a -> b \ ef1, g: b -> c \ ef2): a -> c \ { ef1, ef2 } = x -> g(f(x))

///
/// Pipes the given value `x` into the function `f`.
///
/// Given a value `x` and a function `f` returns `f(x)`.
///
pub def |>(x: a, f: a -> b \ ef): b \ ef = f(x)

///
/// Pipes the given pair `x` into the function `f`.
///
/// Given a pair `x` and a function `f` returns `f(x)`.
///
pub def ||>(x: (a, b), f: a -> (b -> c \ ef)): c \ ef = f(fst(x), snd(x))

///
/// Pipes the given value `x` into the function `f`.
///
/// Given a value `x` and a function `f` returns `x`.
///
pub def !>(x: a, f: a -> Unit \ ef): a \ ef = f(x); x

///
/// Coerces the given value `x`.
///
pub def coerce(x: t): Coerce.Out[t] \ Coerce.Aef[t] with Coerce[t] = Coerce.coerce(x)

///
/// Converts `x` to a string and prints it to standard out followed by a new line.
///
pub def println(x: a): Unit \ IO with ToString[a] =
    System.out.println(x |> ToString.toString)

///
/// Touches the given region capability `rc`.
///
pub def touch(_: Region[r]): Unit \ Write[r] = checked_ecast(())

///
/// Crashes the current process with the given message `m`.
///
@Inline
pub def bug!(m: String): a = unsafe IO {
    printErrorMessage(m);
    throw new RuntimeException(m)
}

///
/// Asserts that this expression is unreachable. Crashes if not.
///
@Inline
pub def unreachable!(): a = unsafe IO {
    printErrorMessage("Reached unreachable expression.");
    throw new RuntimeException("Reached unreachable expression.")
}

///
/// Prints the given error message `m` to standard error.
///
/// Not polymorphic, unlike `bug!` and `unreachable!`, so that there is only one copy of it.
///
@DontInline
def printErrorMessage(m: String): Unit \ IO = {
    System.err.println("*".repeat(80));
    System.err.println("**");
    System.err.println("**  BUG: ${m}");
    System.err.println("**");
    System.err.println("*".repeat(80));
    System.err.println("")
}

///
/// Throws an `IndexOutOfBoundsException` with the given message `m`.
///
pub def indexOutOfBounds!(m: String): a = unsafe IO {
    throw new IndexOutOfBoundsException(m)
}

///
/// Type of unary functions tagged as either pure or impure.
///
pub enum Purity[a: Type, b: Type, ef: Eff] {
    case Pure(a -> b)
    case Impure(a -> b \ ef)
}

///
/// Type of curried binary functions tagged as either pure or impure.
///
pub enum Purity2[a: Type, b: Type, c: Type, ef: Eff] {
    case Pure(a -> b -> c)
    case Impure(a -> b -> c \ ef)
}

///
/// Type of curried ternary functions tagged as either pure or impure.
///
pub enum Purity3[a: Type, b: Type, c: Type, d: Type, ef: Eff] {
    case Pure(a -> b -> c -> d)
    case Impure(a -> b -> c -> d \ ef)
}

///
/// Returns `Purity.Pure(g)` if `f` has no effects.
/// Returns `Purity.Impure(g)` otherwise.
/// The function `g` can then be used in a context that requires
/// it to be pure.
///
pub def purityOf(f: a -> b \ ef): Purity[a, b, ef] =
    match Reflect.reflectEff((ProxyEff.Proxy: ProxyEff[ef])) {
        case Reflect.Purity.Pure   => Purity.Pure(unchecked_cast(f as a -> b \ {}))
        case Reflect.Purity.Impure => Purity.Impure(f)
    }

///
/// Returns `Purity2.Pure(g)` if `f` has no effects.
/// Returns `Purity2.Impure(g)` otherwise.
/// The function `g` can then be used in a context that requires
/// it to be pure.
///
pub def purityOf2(f: a -> b -> c \ ef): Purity2[a, b, c, ef] =
    match Reflect.reflectEff((ProxyEff.Proxy: ProxyEff[ef])) {
        case Reflect.Purity.Pure   => Purity2.Pure(unchecked_cast(f as a -> b -> c \ {}))
        case Reflect.Purity.Impure => Purity2.Impure(f)
    }

///
/// Returns `Purity3.Pure(g)` if `f` has no effects.
/// Returns `Purity3.Impure(g)` otherwise.
/// The function `g` can then be used in a context that requires
/// it to be pure.
///
pub def purityOf3(f: a -> b -> c -> d \ ef): Purity3[a, b, c, d, ef] =
    match Reflect.reflectEff((ProxyEff.Proxy: ProxyEff[ef])) {
        case Reflect.Purity.Pure   => Purity3.Pure(unchecked_cast(f as a -> b -> c -> d \ {}))
        case Reflect.Purity.Impure => Purity3.Impure(f)
    }
