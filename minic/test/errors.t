Caught compile-time errors print the source path, so rewrite the path prefix
to keep the expected output portable.

  $ minic run errors/name.mini 2>&1 | sed 's|error: .*/|error: |'
  error: name.mini 1:9-1:10 - name y

  $ minic run errors/type_arith.mini 2>&1 | sed 's|error: .*/|error: |'
  error: type_arith.mini 1:1-1:9 - type expected int + int or float + float, got int + bool

  $ minic run errors/type_if.mini 2>&1 | sed 's|error: .*/|error: |'
  error: type_if.mini 1:1-1:23 - type expected same type for both if branches, got int and bool

  $ minic run errors/type_call.mini 2>&1 | sed 's|error: .*/|error: |'
  error: type_call.mini 2:1-2:5 - type call of non-function, got int

  $ minic run errors/type_pattern.mini 2>&1 | sed 's|error: .*/|error: |'
  error: type_pattern.mini 1:14-1:15 - type could not match pattern to type

  $ minic run errors/type_cond.mini 2>&1 | sed 's|error: .*/|error: |'
  error: type_cond.mini 1:5-1:6 - type expected boolean, got int

  $ minic run errors/parse_eof.mini 2>&1 | sed 's|error: .*/|error: |'
  error: parse_eof.mini 2:1-2:1 - expected expression

  $ minic run errors/missing_eq.mini 2>&1 | sed 's|error: .*/|error: |'
  error: missing_eq.mini 1:7-1:8 - expected =

  $ minic run errors/missing_rhs.mini 2>&1 | sed 's|error: .*/|error: |'
  error: missing_rhs.mini 1:5-1:6 - expected right expression

  $ minic run errors/missing_rhs_eof.mini 2>&1 | sed 's|error: .*/|error: |'
  error: missing_rhs_eof.mini 2:1-2:1 - expected right expression

  $ minic run errors/parse_char.mini 2>&1 | sed 's|error: .*/|error: |'
  error: parse_char.mini 1:9-1:10 - unexpected char

  $ minic run errors/parse_string.mini 2>&1 | sed 's|error: .*/|error: |'
  error: parse_string.mini 1:9-1:10 - expected closing "

  $ minic run errors/parse_escape.mini 2>&1 | sed 's|error: .*/|error: |'
  error: parse_escape.mini 1:15-1:16 - unexpected escape character

  $ minic run errors/parse_paren.mini 2>&1 | sed 's|error: .*/|error: |'
  error: parse_paren.mini 2:1-2:1 - expected matching )

  $ minic run errors/float_ge.mini 2>&1 | sed 's|error: .*/|error: |'
  error: float_ge.mini 1:1-1:11 - type expected int >= int or char >= char, got float >= float

  $ minic run errors/float_mod.mini 2>&1 | sed 's|error: .*/|error: |'
  error: float_mod.mini 1:1-1:10 - type expected int % int, got float % float

Uncaught runtime errors exit non-zero and do not include a path.

  $ minic run errors/div_zero.mini
  Fatal error: exception Dune__exe__Eval.Div
  [2]

  $ minic run errors/mod_zero.mini
  Fatal error: exception Dune__exe__Eval.Div
  [2]

  $ minic run errors/div_zero_const.mini
  Fatal error: exception Dune__exe__Eval.Div
  [2]

  $ minic run errors/index.mini
  Fatal error: exception Dune__exe__Eval.Range
  [2]
