type loc = int * int
type range = string * (int * int) * (int * int)
type 'a spanned = { v : 'a; span : range }

let print ((_, (a, b), (c, d)) : range) =
  let s = Printf.sprintf "%d:%d - %d:%d" a b c d in
  let s2 = String.make (20 - String.length s) ' ' in
  Printf.printf "%s%s| " s s2;
  ()
