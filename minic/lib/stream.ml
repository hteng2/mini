type ('a, 'b) t = unit -> ('a, 'b) front
and ('a, 'b) front = End of 'b | Head of 'a * ('a, 'b) t

let rec print src =
  match src () with
  | End () -> fun () -> End ()
  | Head (c, src') ->
      print_char c;
      let src'' = print src' in
      fun () -> Head (c, src'')
