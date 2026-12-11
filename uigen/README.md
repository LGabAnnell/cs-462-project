# uigen

## Run in a browser

Use Dune 3.17 or newer. The Wasm compiler also needs Binaryen, which opam
can install through your system package manager. Install the browser build
dependencies in your opam switch, build the bundle, and serve it locally:

```sh
opam install wasm_of_ocaml-compiler js_of_ocaml
opam exec -- dune build --build-dir "$PWD/_build/browser" --profile browser @web/browser
python3 -m http.server 8000 --bind 127.0.0.1 --directory _build/browser/default/web
```

Open <http://127.0.0.1:8000/> in a recent browser with WebAssembly GC support.
The counter starts automatically. Click **+** or **-** to change it. Choose a
built-in example under **Examples**, open a local `.ui` file, or edit the source
and select **Run program**. The page provides input controls for events that
take a payload. Each event button click or form submission runs one tick of
the interpreter.

The **Reactive graph** panel shows dependencies and current node values.
Highlighted event nodes show which events occurred on the displayed tick.
Running a program resets the graph to tick 0.

## Run in a terminal

Run a UI program from a file. At startup, the interpreter shows how to enter
each event on standard error. An event with no required payload is shown as
`increment`. An event that takes an integer is shown as `reading=<Int>`, where
`<Int>` stands for an integer such as `42`. The interpreter prints the initial
HTML frame to standard output, then reads event lines from standard input
until EOF.

```sh
dune exec uigen -- examples/counter.ui
```

For the counter, enter `increment` or `decrement` on a line. A line is one
tick and may contain multiple event occurrences separated by spaces. Each
event name may occur only once per tick. Supply scalar payloads using
`name=literal`, for example `reading=-3`,
`name="Ada Lovelace"`, or `ready=true`. A Unit event accepts either `click`
or `click=()`. Blank lines advance time without producing a frame. Invalid
lines are reported on standard error without advancing time.

Frames begin with `<!-- tick N -->`. A new frame is printed only when the
rendered HTML changes, so tick numbers can have gaps. Text is escaped for
HTML and containers use two-space indentation.

With no file argument, the entire standard input is the program. The
interpreter prints its initial frame and exits.

```sh
printf 'render text "Hello"\n' | dune exec uigen --
```

Programs are checked before execution. The `render` expression must produce
`UI`. Event declarations accept `Int`, `Bool`, `String`, or `Unit` and must
precede their uses. Event names cannot be rebound. `button` takes the name of
a declared Unit event. Built-in names are reserved and must be applied to all
their arguments. Reactive built-ins cannot appear in a function body.
Optional `let` annotations are checked. Parentheses group expressions and
negative integer arguments, such as `show (-3)`. Integers use 63-bit wrapping
arithmetic.

For debugging, `--mode eval` evaluates a non-reactive program and prints its
value. `--mode construct` prints the initial graph before stabilization.
Both modes perform source validation and type checking, accept non-UI render
expressions, and do not read event lines.

## Vim support

Add the repository's `vim` directory to Vim's runtime path (adjust the path to
match your checkout):

```vim
set runtimepath^=/path/to/uigen/vim
filetype off
filetype plugin on
syntax on
```

Vim will detect `.ui` files as UIgen and enable syntax highlighting and
2-space indentation settings. The `.ui` extension is also used by other
formats; use `:set filetype=...` or adjust the detection rule if needed.
