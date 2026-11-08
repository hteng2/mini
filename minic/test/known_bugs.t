Regression tests for previously confirmed compiler bugs. Each case states
the intended behavior. All cases currently pass.

Do not run `dune runtest --auto-promote` to "fix" a failure here without
checking that the new behavior is actually correct.

A constant-condition if statement must still run the selected branch.

  $ minic run cases/known_constant_if.mini
  ran

`!=` on bool must not lower to `=`.

  $ minic run cases/known_bool_neq.mini
  true
  false

Polymorphic functions returning a composite type must substitute their type
variables in the call result.

  $ minic run cases/known_poly_composite.mini
  7
  7

The results of `list` and `seq` must be usable.

  $ minic run cases/known_list_result.mini
  0
  9

  $ minic run cases/known_seq_result.mini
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

A malformed import must produce a diagnostic instead of an assertion failure.

  $ minic run errors/known_bad_import.mini 2>&1 | grep -c '^error:' || true
  1

Constant folding must not raise OCaml's Division_by_zero.

  $ minic run errors/known_div_zero_const.mini 2>&1 | grep -c 'Division_by_zero' || true
  0

Compile errors must exit non-zero.

  $ minic run errors/known_type_error.mini > /dev/null 2>&1 || echo failed
  failed
