# minic test suite

Black-box golden tests for the Mini compiler. They drive the `minic`
executable through dune's cram runner and compare its output with the
expectations recorded in the `.t` files.

## Running

```sh
cd minic
dune runtest
```

After an intentional behavior change, regenerate the expectations with:

```sh
# Review the diff before promoting: known_bugs.t encodes intended behavior.
dune runtest --auto-promote
```

## Layout

| Path           | Description                                                     |
| -------------- | --------------------------------------------------------------- |
| `cases/`       | Programs that must compile and run, grouped by language feature |
| `errors/`      | Parse, name, type and runtime failures                          |
| `language.t`   | Runs every program in `cases/`                                  |
| `errors.t`     | Checks compiler diagnostics and uncaught runtime errors         |
| `cli.t`        | Checks the command-line usage text                              |
| `bytecode.t`   | Checks the `build` output against the encoding in `docs/vm.md`  |
| `known_bugs.t` | Intended-behavior regressions for fixed compiler bugs           |

`minic run` only prints what the program itself writes. Programs in
`cases/` still end in `()` where it makes the sequence of expressions
well-formed, but the unit result is no longer printed.

Compile-time diagnostics include the absolute source path. The tests pipe
those through `sed` so the expectations do not depend on the checkout
location.

## Regression tests

`known_bugs.t` asserts the intended behavior for bugs that were found while
building this suite. All cases currently pass; keep them green when changing
the compiler. Files with a `known_` prefix under `cases/` and `errors/` are
fixtures for that file only and are not picked up by `language.t` or
`errors.t`.

Covered regressions:

- constant-condition `if` statements must not drop their side effect;
- calls with side-effecting functions or arguments must not be dropped as pure;
- calls in non-tail blocks must not become tail calls;
- constant propagation respects scoping, substitutes only pure bindings, and
  still reports propagated `% 0` / out-of-bounds index errors at runtime;
- `!=` on `bool` must not lower to `=`;
- polymorphic functions returning tuples/lists must substitute their type
  variables (`list` results included);
- the documented `T[]` list type syntax must parse;
- `fun` declarations must allow a tuple return type;
- tuple arity mismatches must produce a diagnostic, not crash;
- constant folding must not raise OCaml's `Division_by_zero`;
- compile errors must exit non-zero.

Not yet automated because the intended behavior is not specified: trailing
semicolons at end of file and the interpreter/`minir` float formatting
difference.
