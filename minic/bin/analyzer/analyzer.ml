open Minic_lib

let analyze ds =
  try
    ds |> Symresolver.run
    (* |> (fun ir1 ->
  Ir1.print (fst ir1) 0;
  ir1) *)
    |> Typechecker.run
  with
  | Symresolver.NameError { v; span = sn, (a, b), (c, d) } ->
      Printf.printf "error: %s %d:%d-%d:%d - name %s\n" sn a b c d v;
      exit 1
  | Types.TypeError { v; span = sn, (a, b), (c, d) } ->
      Printf.printf "error: %s %d:%d-%d:%d - type %s\n" sn a b c d v;
      exit 1
