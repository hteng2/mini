Regression tests for previously confirmed compiler bugs. Each case states
the intended behavior. All cases currently pass.

Do not run `dune runtest --auto-promote` to "fix" a failure here without
checking that the new behavior is actually correct.

A constant-condition if statement must still run the selected branch.

  $ minic run cases/known_constant_if.mini
  ran

The optimizer must not drop calls whose function expression, body, or
argument has a side effect.

  $ minic run cases/known_function_purity.mini
  A
  B
  C
  D arg
  E
  end

A pure call in a non-tail position must be eliminated.

  $ printf '(fn () : int 42) ();\n()\n' > pure_call.mini
  $ printf '()\n' > unit.mini
  $ minic build pure_call.mini pure_call.mbc
  $ minic build unit.mini unit.mbc
  $ cmp pure_call.mbc unit.mbc && echo identical
  identical

A call inside a nested block that is not in tail position must not become a
tail call.

  $ minic run cases/known_block_tail_call.mini
  g
  after
  after2
  42

Constant propagation must respect scoping and only substitute pure bindings.

  $ minic run cases/known_const_prop.mini
  42
  20
  10
  5
  1
  f
  1
  after
  3

Once a pure constant is propagated, its use folds away entirely.

  $ printf 'let x = 42;\nx + 1;\n()\n' > const_use.mini
  $ printf 'let x = 42;\n()\n' > const_ref.mini
  $ minic build const_use.mini const_use.mbc
  $ minic build const_ref.mini const_ref.mbc
  $ cmp const_use.mbc const_ref.mbc && echo identical
  identical

A propagated divisor of zero must still fail at runtime.

  $ minic run errors/known_const_mod_zero.mini
  Fatal error: exception Dune__exe__Eval.Div
  [2]

A propagated out-of-bounds index must still fail at runtime.

  $ minic run errors/known_const_index.mini
  Fatal error: exception Dune__exe__Eval.Range
  [2]

`!=` on bool must not lower to `=`.

  $ minic run cases/known_bool_neq.mini
  true
  false

Polymorphic functions returning a composite type must substitute their type
variables in the call result.

  $ minic run cases/known_poly_composite.mini
  7
  7

The results of `list` must be usable.

  $ minic run cases/known_list_result.mini
  0
  9

The documented `T[]` list type syntax must parse.

  $ minic run cases/known_char_array_type.mini
  ok

`fun` declarations must allow a parenthesized tuple return type.

  $ minic run cases/known_fun_tuple_return.mini
  7

A tuple arity mismatch must produce a diagnostic instead of crashing.

  $ minic run errors/known_tuple_arity.mini 2>&1 | grep -c '^error:' || true
  1

Constant folding must not raise OCaml's Division_by_zero.

  $ minic run errors/known_div_zero_const.mini 2>&1 | grep -c 'Division_by_zero' || true
  0

Compile errors must exit non-zero.

  $ minic run errors/known_type_error.mini > /dev/null 2>&1 || echo failed
  failed
