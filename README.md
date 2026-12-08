# Advent of Code 2026

OCaml solutions built with Dune, using OCaml 5.5.2 and Dune 3.24 or newer.
Dependencies are managed by opam; Dune package management is explicitly disabled
in `dune-workspace` because Z3's bindings embed installation paths that do not
survive Dune's dependency-build sandbox relocation.

## Setup

Use an opam switch with OCaml 5.5.2. To create a project-local switch:

```sh
opam switch create . ocaml-base-compiler.5.5.2 --no-install
eval $(opam env)
opam install . --deps-only
```

If you already have a suitable switch, just activate it and run
`opam install . --deps-only`. Install any system dependencies requested by opam
(including LLVM on Homebrew-based macOS systems).

## Build and run

```sh
opam exec -- dune build
opam exec -- dune exec day01 < input/01.txt
```

Package metadata is maintained in `dune-project`; `adventofcode.opam` is generated
by Dune and checked in for opam. After changing dependencies, regenerate it with
`dune build @opam --auto-promote` and run `opam install . --deps-only` again.

## Layout

- `bin/`: one executable per day.
- `lib/`: the `advent` library for shared helpers.
