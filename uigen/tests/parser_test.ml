open Uigen
open Ast

let parse ?(filename = "") source =
  match Parse.program ~filename source with
  | Ok program -> program
  | Error _ -> failwith ("parse: " ^ source)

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
      let program = parse ("render " ^ source) in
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
  let program = parse ~filename:"example.ui" source in
  (match program.Ast.declarations with
   | [Ast.Event_declaration (name, typ)] ->
       check_span "event name" 6 11 name.span;
       check_span "event type" 14 18 typ.span
   | _ -> failwith "unexpected declaration");
  (match program.render.value with
   | Ast.Builtin (Builtin.Text, [argument]) ->
       check_span "string including quotes" 31 38 argument.span;
       (match argument.span with
        | Some span when span.start_pos.pos_fname = "example.ui" &&
                         span.start_pos.pos_lnum = 2 -> ()
        | _ -> failwith "string filename or line is incorrect")
   | _ -> failwith "unexpected render expression");
  let source = "render fn (arg : List (Int -> Bool)) -> arg" in
  let program = parse source in
  match program.render.value with
  | Ast.Lambda (name, typ, _) ->
      check_span "lambda binder" 11 14 name.span;
      check_span "lambda type" 17 35 typ.span
  | _ -> failwith "unexpected lambda"

let () =
  let source = "let a : Int = let x = 1 in x\n  let b : String = \"let event render\"\n  render b" in
  let program = parse ~filename:"fallback.ui" source in
  let check_position label start finish line column span =
    check_span label start finish span;
    match span with
    | Some span ->
        let position = span.start_pos in
        assert (position.pos_fname = "fallback.ui");
        assert (position.pos_lnum = line);
        assert (position.pos_cnum - position.pos_bol = column)
    | None -> assert false
  in
  (match program.declarations with
   | [Let (a, _, { value = Let_in _; _ }); Let (b, Some typ, value)] ->
       assert (a.value = "a" && b.value = "b");
       check_position "second name" 35 36 2 6 b.span;
       check_position "second type" 39 45 2 10 typ.span;
       check_position "second value" 48 66 2 19 value.span
   | _ -> failwith "fallback declarations");
  check_position "render" 76 77 3 9 program.render.span

let () =
  let check source kind start finish line column =
    match Parse.program ~filename:"errors.ui" source with
    | Ok _ -> failwith "expected parse error"
    | Error error ->
        assert (error.kind = kind);
        check_span "error" start finish (Some error.span);
        let position = error.span.start_pos in
        assert (position.pos_fname = "errors.ui" && position.pos_lnum = line);
        assert (position.pos_cnum - position.pos_bol = column)
  in
  check "render " Parse.Syntax_error 7 7 1 7;
  check "let a = 1\n  let b = 2\nrender [b;]" Parse.Syntax_error 22 28 3 0;
  check "let a = 1\n  let b = 2\nrender @"
    (Parse.Lexical_error "Unexpected character: '@'") 29 30 3 7;
  check "render 4611686018427387904"
    (Parse.Lexical_error "Integer out of range: 4611686018427387904") 7 26 1 7

let () =
  let cases = [
    "show", Builtin.Show, 1;
    "text", Builtin.Text, 1;
    "button", Builtin.Button, 2;
    "column", Builtin.Column, 1;
    "row", Builtin.Row, 1;
    "dyn", Builtin.Dyn, 1;
    "map", Builtin.Map, 2;
    "map2", Builtin.Map2, 3;
    "mapE", Builtin.MapE, 2;
    "filterE", Builtin.FilterE, 2;
    "mergeWith", Builtin.MergeWith, 3;
    "fold", Builtin.Fold, 3;
    "hold", Builtin.Hold, 2;
    "snapshot", Builtin.Snapshot, 3;
  ] in
  List.iter (fun (name, expected, arity) ->
    let source = "render " ^ name ^ String.concat "" (List.init arity (fun _ -> " 1")) in
    match (parse source).render.value with
    | Builtin (actual, arguments) when actual = expected && List.length arguments = arity -> ()
    | _ -> failwith ("unexpected built-in parse: " ^ name)) cases
