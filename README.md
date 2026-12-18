# A DSL for UI generation

This project aims to define the specifications and show a sample implementation of a user interface (UI) generating language with a reactive runtime.

## Specification 

The specification can be found in [./report](./report). Note that if you are building with TexStudio, you will need to change the bibliography backend to `Biber`.

To build with pdflatex, you can use [./report/build.sh](./report/build.sh)

## Implementation

The implementation can be found in [uigen](./uigen).

Try the [online demo](https://uigen.chezgab.ch). The `web` branch contains the
browser version of uigen and the demo website.

1. The parser and evaluator are implemented as a library under [uigen/src](./uigen/src).
2. Under [uigen/bin](./uigen/bin) there is a caller program that uses the library and can run programs.
3. For a few examples of the language itself, see [uigen/tests/programs](./uigen/tests/programs) and [uigen/examples](./uigen/examples).

## Build and run

Build:

```bash
$ cd uigen
$ dune build
```

Run (example with a program):

```bash
$ cd uigen
$ dune exec uigen -- tests/programs/functions.ui
```
