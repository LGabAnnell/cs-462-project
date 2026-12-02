open Uigen
open Ast

let id name = unlocated (Identifier name)
let binary op left right = unlocated (Binary (op, left, right))
let apply left right = unlocated (Apply (left, right))

let cases =
  [ ( "f x * y + z ^ a == b < c",
      binary Less_than
        (binary Equal
           (binary Concat
              (binary Add (binary Multiply (apply (id "f") (id "x")) (id "y"))
                 (id "z"))
              (id "a"))
           (id "b"))
        (id "c") );
    ( "a - b - c * d",
      binary Subtract (binary Subtract (id "a") (id "b"))
        (binary Multiply (id "c") (id "d")) );
    ( "a ^ b ^ c",
      binary Concat (id "a") (binary Concat (id "b") (id "c")) );
    ( "f x y", apply (apply (id "f") (id "x")) (id "y") );
    ( "fn (x : Int) -> x + y * z",
      unlocated (Lambda (unlocated "x", unlocated Int, binary Add (id "x") (binary Multiply (id "y") (id "z")))) );
    ( "f fn (x : Int) -> x y + z",
      apply (id "f")
        (unlocated (Lambda (unlocated "x", unlocated Int, binary Add (apply (id "x") (id "y")) (id "z")))) );
    ( "let x = f y in x + z * w",
      unlocated (Let_in (unlocated "x", None, apply (id "f") (id "y"), binary Add (id "x") (binary Multiply (id "z") (id "w")))) );
    ( "if a then if b then c else d else e + f",
      unlocated (If (id "a", unlocated (If (id "b", id "c", id "d")), binary Add (id "e") (id "f"))) );
    ( "if a then b else let x = c in x y + z",
      unlocated (If (id "a", id "b",
          unlocated (Let_in (unlocated "x", None, id "c", binary Add (apply (id "x") (id "y")) (id "z"))))) );
    ( "[fn (x : Int) -> x + y; f z]",
      unlocated (List_literal [unlocated (Lambda (unlocated "x", unlocated Int, binary Add (id "x") (id "y"))); apply (id "f") (id "z")]) ) ]

let rec same_expression left right =
  match left.value, right.value with
  | Literal a, Literal b -> a = b
  | Identifier a, Identifier b -> a = b
  | Lambda (a, t, x), Lambda (b, u, y) -> a.value = b.value && t.value = u.value && same_expression x y
  | Builtin (a, xs), Builtin (b, ys) -> a = b && List.length xs = List.length ys && List.for_all2 same_expression xs ys
  | Apply (a, b), Apply (c, d) -> same_expression a c && same_expression b d
  | Let_in (a, t, x, y), Let_in (b, u, z, w) -> a.value = b.value && Option.map (fun x -> x.value) t = Option.map (fun x -> x.value) u && same_expression x z && same_expression y w
  | If (a, b, c), If (d, e, f) -> same_expression a d && same_expression b e && same_expression c f
  | Binary (op, a, b), Binary (other, c, d) -> op = other && same_expression a c && same_expression b d
  | List_literal xs, List_literal ys -> List.length xs = List.length ys && List.for_all2 same_expression xs ys
  | _ -> false

let () =
  List.iter
    (fun (source, expected) ->
      let program = Parser.program Lexer.token (Lexing.from_string ("render " ^ source)) in
      if not (same_expression program.render expected) then failwith ("Unexpected parse: " ^ source))
    cases


let check_span label expected_start expected_end = function
  | None -> failwith (label ^ " has no source span")
  | Some (span : Ast.span) ->
      let start = span.start_pos.Lexing.pos_cnum in
      let finish = span.end_pos.Lexing.pos_cnum in
      if start <> expected_start || finish <> expected_end then
        failwith (Printf.sprintf "%s span is %d..%d, expected %d..%d"
                    label start finish expected_start expected_end)

let () =
  let source = "event click : Unit\nrender text \"hi\\n!\"" in
  let lexbuf = Lexing.from_string source in
  Lexing.set_filename lexbuf "example.ui";
  let program = Parser.program Lexer.token lexbuf in
  (match program.Ast.declarations with
   | [Ast.Event_declaration (name, typ)] ->
       check_span "event name" 6 11 name.span;
       check_span "event type" 14 18 typ.span
   | _ -> failwith "unexpected declaration");
  (match program.render.value with
   | Ast.Builtin ("text", [argument]) ->
       check_span "string including quotes" 31 38 argument.span;
       (match argument.span with
        | Some span when span.start_pos.pos_fname = "example.ui" &&
                         span.start_pos.pos_lnum = 2 -> ()
        | _ -> failwith "string filename or line is incorrect")
   | _ -> failwith "unexpected render expression");
  let source = "render fn (arg : List (Int -> Bool)) -> arg" in
  let program = Parser.program Lexer.token (Lexing.from_string source) in
  match program.render.value with
  | Ast.Lambda (name, typ, _) ->
      check_span "lambda binder" 11 14 name.span;
      check_span "lambda type" 17 35 typ.span
  | _ -> failwith "unexpected lambda"
