# Flix Compiler - Developer Guide

## Running the Compiler

The project uses [Mill](https://mill-build.org/) as its build tool.

- `./mill flix.compile` — Compile the compiler itself
- `./mill flix.run <file.flix>` — Run a Flix source file through the compiler (should take at most 3 minutes)
- `./mill flix.assembly` — Build a fat JAR at `out/flix/assembly.dest/out.jar`

## Running Tests

**Step 1:** First, verify the standard library compiles by running an empty file:

```bash
touch out/empty.flix && ./mill flix.run out/empty.flix
```

This catches standard library compilation errors early.

**Step 2:** Write a minimal test case (positive or negative) in `out/example.flix` and run it with `./mill flix.run out/example.flix`. This gives a fast feedback loop before running the full test suite.

**Step 3:** Once both pass, run the test suite:

- `./mill flix.test.testForked "-oC"` — Run all tests (preferred; `-oC` suppresses passing test output, should take at most 10 minutes)
- `./mill flix.test` — Run all tests (verbose)
- `./mill flix.test.testOnly <pattern>` — Run specific test suites by fully qualified class name

Examples:

```bash
./mill flix.test.testOnly ca.uwaterloo.flix.language.phase.TestTyper
./mill flix.test.testOnly ca.uwaterloo.flix.language.phase.TestLexer
./mill flix.test.testOnly 'ca.uwaterloo.flix.language.phase.*'
```

**Tip:** If `flix.test` fails due to an error in a Flix test file (e.g. `main/test/flix/Test.Exp.IfThen.flix`), it is faster to iterate with `./mill flix.run main/test/flix/Test.Exp.IfThen.flix` than to rerun the full test suite.

**Note:** Flix test files that reference `dev.flix.test.*` classes (test Java classes) will fail when run via `flix.run` because those classes are only on the classpath during `flix.test`. These failures are expected — use the test suite to run them.

## Benchmarking Performance

When asked to benchmark the performance impact of a change, run:

```bash
Xperf --frontend --par --n 50
```

If the numbers are not stable, increase the sample count to `--n 100` or `--n 250`.

Never run Xperf interleaved (e.g. alternating runs of the baseline and the change). It is always better to increase `--n` instead.

If asked to do an extensive comparison, use `--n 250` or `--n 500`.

Drop `--frontend` if the change affects the backend, so the benchmark covers the full pipeline.

**Always pin the heap at 8 GB.** `./mill flix.run` does this already through `forkArgs` in `build.mill`. When running from the fat jar, pass the flags yourself:

```bash
java -Xms8g -Xmx8g -jar out/flix/assembly.dest/out.jar Xperf --frontend --par --n 500
```

Never compare runs made with different heap settings. An unpinned default heap is about 20% slower on the frontend and the gap is not the same in every phase.

Run master and the change from checkouts of their own commits (master is the merge base), one run per side, master first, same JDK, idle machine. Numbers that go into a PR come from an `--n 500` run. Never drop warm-up iterations: every statistic is over all iterations.

## Profiling with `--top`

`--top` shows a live, top-style TUI of where the compiler spends its time: one row per def with its phase, allocation, time, `%cpu` and `%wall`. Run it from the fat JAR in a real terminal, with the heap pinned as for benchmarks:

```bash
./mill flix.assembly
java -Xms8g -Xmx8g -jar out/flix/assembly.dest/out.jar --top foo.flix
```

When compilation finishes, the phase label in the top-left corner changes to `done` and the TUI waits for `q`. Pressing `q` before that abandons the compilation and exits with code 130.

With `--json`, `--top` also writes the profile to `./build/top/`:

- `summary.json` — the dashboard: `elapsed`, `threads`, `heap`, and the `observed` and `blind` time.
- `phases.json` — one row per phase, in pipeline order.
- `modules.json` — one row per module, slowest first.
- `defs.json` — one row per def, slowest first.

The fields are named after the TUI columns (`time`, `alloc`, `cns`, `mono`, ...), which the `?` help screen explains. The files hold every row of every table with no filter applied. Times are in whole milliseconds and sizes in bytes, and there are no percentages. Each table has one row per line, so `head -21 build/top/defs.json` shows the 20 slowest defs. A def is identified by `def`, `source` and `line` together, since instance defs share a name.

The files are written when the label changes to `done`, before `q` is pressed, and replace those of the previous run. A compilation that fails, crashes or is abandoned with `q` writes nothing and leaves the old files in place.

The TUI is turned off when the JVM has no console (`System.console() == null` in `Main.scala`). So `./mill flix.run --top foo.flix` from a non-interactive shell, or the JAR with its output redirected, prints nothing and exits 0. `--top --json` still profiles the compiler and writes the files, so the numbers need no terminal:

```bash
java -Xms8g -Xmx8g -jar out/flix/assembly.dest/out.jar check --top --json foo.flix
```

To capture the screen itself without an interactive terminal (Windows):

1. From the repository root, start the JAR in a hidden console window of a known size:

   ```powershell
   $p = Start-Process cmd.exe -ArgumentList '/c', 'chcp 65001 >nul & mode con: cols=170 lines=45 & java -Xms8g -Xmx8g -jar out\flix\assembly.dest\out.jar --top foo.flix' -WorkingDirectory $PWD -WindowStyle Hidden -PassThru
   ```

2. Read that window's screen buffer through `kernel32` P/Invoke: `FreeConsole`, `AttachConsole($p.Id)`, open `CONOUT$` with `CreateFileW`, get the size from `GetConsoleScreenBufferInfo`, and read each row with `ReadConsoleOutputCharacterW`.
3. Poll every 500 ms until the text contains `done`, read once more, then end the process with `taskkill /T /F /PID $p.Id`.

`mode con` sets how much is captured: the table fills the window height and the def name column takes the spare width. `chcp 65001` keeps the progress bar and sparkline characters intact.

On macOS, use a pseudo-terminal from Python instead:

1. `pty.fork()`. In the child, set the size with a `TIOCSWINSZ` ioctl on fd 0, set `LC_ALL=en_US.UTF-8` (the `chcp 65001` counterpart) and `TERM=xterm-256color`, and `exec` the `java` command above.
2. Read the master fd. Each repaint is one frame between `ESC[?2026h` and `ESC[?2026l`; strip the ANSI codes from it.
3. When a frame contains `done`, keep the next one, write `q` to the master fd, and read to EOF.

## Commit Messages

Commit messages must start with a lowercase prefix followed by a colon and space:

- `feat:` — new feature or capability
- `fix:` — bug fix
- `refactor:` — code restructuring with no behavior change
- `chore:` — maintenance tasks (dependencies, CI, gitignore, etc.)
- `perf:` — performance improvement

Example: `feat: add type argument support for new object expressions`

## Branch Names

Branch names must be prefixed with the same categories as commit messages:

- `feat/` — new feature or capability
- `fix/` — bug fix
- `refactor/` — code restructuring with no behavior change
- `chore/` — maintenance tasks (dependencies, CI, gitignore, etc.)
- `perf/` — performance improvement

Example: `refactor/simplify-type-reduction`

## GitHub Pull Requests

- Omit the testing section from the PR description.
- A PR that claims a performance change has a `## Performance` section with one `###` subsection per machine, in alphabetical order by machine name. Each subsection contains, in this order:
  1. One sentence with the setup: the Xperf command, the OS, the JDK, "heap pinned at 8 GB", one run per side, the master commit first and then the PR commit.
  2. This table, every statistic over all iterations:

     | Throughput (lines/s) | master | this PR | Change |
     |---|---|---|---|
     | Median | | | **+x.x%** |
     | p10 | | | |
     | p90 | | | |
     | Best | | | |
     | Iterations below 90% of median | | | |

  3. One sentence naming the phase that moved, with its median before and after, and stating that every other phase is within N ms.

## Writing Flix Code

If you are unsure about Flix syntax, consult: https://doc.flix.dev/for-llms.html

Key syntax reminders (Flix v0.68.0+):

- **Main function:** `def main(): Unit \ IO = ...`
  Access command-line args via `Env.getArgs()`, not as parameters.
- **Effects** use `\` (backslash), not `&`:
  `def divide(x: Int32, y: Int32): Int32 \ DivByZero`
- **Effect operations** are called like regular functions — no `do` keyword:
  `DivByZero.divByZero()`
- **Effect handlers** use `run`/`with handler`:
  ```
  run { ... } with handler EffectName { def operation(...) = ... }
  ```
  Chain multiple handlers — never nest multiple `run` blocks.
- **Java interop:** `import` at file/module top level, use `new ClassName()` and `object.method()`. Prefix pure Java methods with `unsafe`. All Java interop carries the `IO` effect.
- **Annotations** are uppercase: `@Test`, `@Parallel`, `@Lazy`, `@MustUse`.

## Temporary Files

All temporary files (e.g. scratch `.flix` files) should be placed in the `out/` directory.
