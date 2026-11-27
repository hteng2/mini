# Mini

This is the repository for the Mini language, containing the compiler/interpreter, runtime, and documentation.

## What is Mini

Mini is a small functional language dedicated to clarity, correctness, and performance, featuring a simple, unambiguous grammar, robust type system, and a growing code optimization process.

The Mini compiler (minic) outputs a statically linked bytecode runnable via the Mini runtime (minir), but also serves as an interpreter.

## Documentation

- [Grammar](docs/grammar.md)
- [Tokens](docs/tokens.md)
- [Types](docs/types.md)
- [Builtins](docs/builtins.md)
- [VM](docs/vm.md)

## Building

**minic**

```bash
cd minic; dune build
```

**minir**

```bash
cd minir; cargo build
```
