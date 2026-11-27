open Minic_lib
module H = Hashtbl.Make (String)

let parse_file file =
  let rec src_to_stream src =
   fun () ->
    match In_channel.input_char src with
    | Some c -> Stream.Head (c, src_to_stream src)
    | None -> Stream.End ()
  in
  let src = open_in file |> src_to_stream in
  let ts = Lexer.stream src file in
  Parser.parse ts file

let print_usage () =
  print_endline "usage: minic <subcommand>";
  print_endline "  subcommands:";
  print_endline
    "    run   <src>       - performs compiler checks then runs the program";
  print_endline
    "    build <src> <out> - generates a bytecode file runnable with minir"

let () =
  if Array.length Sys.argv < 2 then (
    print_usage ();
    exit 1);
  match Sys.argv.(1) with
  | "run" ->
      if Array.length Sys.argv <> 3 then (
        print_usage ();
        exit 1);
      Sys.argv.(2) |> parse_file |> Analyzer.analyze |> Optimizer.run
      |> Lowering.run |> Eval.run
      |> fun _ -> ()
  | "build" ->
      if Array.length Sys.argv <> 4 then (
        print_usage ();
        exit 1);
      Sys.argv.(2) |> parse_file |> Analyzer.analyze |> Optimizer.run
      |> Lowering.run
      |> Codegen.run Sys.argv.(3)
  | _ ->
      print_usage ();
      exit 1
