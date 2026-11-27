# Builtins

Mini programs have a fixed set of builtin functions in scope by default.
They are implemented by both the interpreter (`minic run`) and the runtime
(`minir`).

`string` is a predefined alias for `list char`.

| Builtin     | Type                        | Description                                                                                                  |
| ----------- | --------------------------- | ------------------------------------------------------------------------------------------------------------ |
| `print`     | `string -> unit`            | Write a string to standard output without a trailing newline.                                                |
| `println`   | `string -> unit`            | Write a string to standard output followed by a newline.                                                     |
| `readline`  | `unit -> string`            | Read one line from standard input, without the trailing line ending.                                         |
| `itoa`      | `int -> string`             | Convert an integer to its decimal representation.                                                            |
| `ftoa`      | `float -> string`           | Convert a float to a string.                                                                                 |
| `ftoi`      | `float -> int`              | Convert a float to an integer, truncating toward zero.                                                       |
| `itof`      | `int -> float`              | Convert an integer to a float.                                                                               |
| `atoi`      | `string -> int`             | Parse an integer, returning `0` when the input is not a valid integer.                                       |
| `rand`      | `unit -> float`             | Return a uniformly distributed float in the range `[0, 1)`.                                                  |
| `list`      | `(int -> 'a, int) -> list 'a` | Build a list of the given length by calling the function with each index from `0` to `n - 1`, in order.    |
| `len`       | `list 'a -> int`            | Return the number of elements in a list.                                                                     |

## Notes

- `print` and `println` expect a string (`list char`); use `itoa` or `ftoa`
  to print numbers.
- `readline` strips the line ending, so `atoi(readline())` sees only the
  digits.
- `list(fn, n)` invokes `fn` in order from `0` to `n - 1`. When `n` is `0`
  it returns the empty list.
- `len` works for strings as well as other lists: `len("hello")` is `5`.
- `ftoa` formatting may differ slightly between the interpreter and the
  runtime for whole floats (for example `7.` versus `7`).

## Examples

```mini
println(itoa(len([10, 20, 30])));   # 3
println(itoa(atoi("42")));          # 42
println(itoa(atoi("nope")));        # 0

let squares = list(fn (i : int) : int (i * i), 4);
println(itoa(len(squares)));        # 4
```

The VM reserves the first frame slots for the builtins in the order listed
above.
