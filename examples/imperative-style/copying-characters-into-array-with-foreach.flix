// Easily iterate over arrays with foreach-loops.
def main(): Unit \ IO = region rc {
    // Create a string to separate characters of.
    let s = "Flix is cool!";

    // Array to store 8 chars in.
    let xs = Array.repeat(rc, 8, 'a');

    // Print contents of `xs`.
    Array.forEach(println, xs);

    //
    // Enumerate the chars of `s` along
    // with the index of the char.
    // The loop has a guard to avoid
    // out of bounds errors.
    // It also matches the pattern of the
    // elements returned by `ForEach.withIndex`.
    //
    foreach ((i, x) <- ForEach.withIndex(String.toList(s));
             if i < Array.length(xs))
        Array.put(x, i, xs);
    println(Array.toString(xs))
}
