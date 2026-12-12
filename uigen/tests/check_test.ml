open Uigen
open Ast

let parse ?(filename = "") source =
  match Parse.program ~filename source with
  | Ok program -> program
  | Error _ -> failwith ("parse: " ^ source)

let id x = unlocated (Identifier x)
let int n = unlocated (Literal (Integer (Int64.of_int n)))
let bool b = unlocated (Literal (Boolean b))
let string s = unlocated (Literal (String_literal s))
let fn name typ body = unlocated (Lambda (unlocated name, unlocated typ, body))
let builtin name args = unlocated (Builtin (name, args))
let program declarations render = { declarations; render }
let event name typ = Event_declaration (unlocated name, unlocated typ)
let let_ name value = Let (unlocated name, None, value)

let errors ?(require_ui = false) p =
  match Check.check_all ~require_ui p with
  | Ok t -> failwith ("Expected errors, got " ^ Check.string_of_type t)
  | Error errors -> errors

let ok ?(require_ui = false) name p expected =
  match Check.check_all ~require_ui p with
  | Ok actual when actual = expected -> ()
  | Ok actual -> failwith (name ^ " returned " ^ Check.string_of_type actual)
  | Error es -> failwith (name ^ " rejected: " ^ String.concat "; " (List.map (fun (e : Check.diagnostic) -> e.message) es))

let contains text fragment =
  let len = String.length fragment in
  let rec loop i =
    i + len <= String.length text && (String.sub text i len = fragment || loop (i + 1)) in
  loop 0

let expect_errors name p fragments =
  let es = errors p in
  if List.length es <> List.length fragments then
    failwith (name ^ " produced " ^ string_of_int (List.length es) ^ " errors: " ^
      String.concat "; " (List.map (fun (e : Check.diagnostic) -> e.message) es));
  List.iter2 (fun (e : Check.diagnostic) fragment ->
    if not (contains e.message fragment) then failwith (name ^ " missing " ^ fragment ^ " in " ^ e.message)) es fragments

let () =
  let inc = fn "n" Int (unlocated (Binary (Add, id "n", int 1))) in
  let plus = fn "a" Int (fn "b" Int (unlocated (Binary (Add, id "a", id "b")))) in
  let ev = event "e" Int in
  let declarations = [ev; event "click" Unit; let_ "held" (builtin Builtin.Hold [int 0; id "e"])] in
  let one builtin_id args typ = ok (Builtin.name builtin_id) (program declarations (builtin builtin_id args)) typ in
  one Builtin.Show [int 1] String;
  one Builtin.Text [string "hello"] UI;
  one Builtin.Button [string "go"; id "click"] UI;
  one Builtin.Column [unlocated (List_literal [])] UI;
  one Builtin.Row [unlocated (List_literal [])] UI;
  one Builtin.Dyn [builtin Builtin.Map [fn "n" Int (builtin Builtin.Text [builtin Builtin.Show [id "n"]]); id "held"]] UI;
  one Builtin.Map [inc; id "held"] (Behaviour Int);
  one Builtin.Map2 [plus; id "held"; id "held"] (Behaviour Int);
  one Builtin.MapE [inc; id "e"] (Event Int);
  one Builtin.FilterE [fn "n" Int (unlocated (Binary (Less_than, id "n", int 3))); id "e"] (Event Int);
  one Builtin.MergeWith [plus; id "e"; id "e"] (Event Int);
  one Builtin.Fold [int 0; plus; id "e"] (Behaviour Int);
  one Builtin.Hold [int 0; id "e"] (Behaviour Int);
  one Builtin.Snapshot [plus; id "e"; id "held"] (Event Int);
  let ui_event = builtin Builtin.MapE [fn "n" Int (unlocated (List_literal [builtin Builtin.Text [string "x"]])); id "e"] in
  ok "hold empty" (program declarations (builtin Builtin.Hold [unlocated (List_literal []); ui_event])) (Behaviour (List UI));
  ok "fold empty" (program declarations (builtin Builtin.Fold [unlocated (List_literal []); fn "xs" (List UI) (fn "n" Int (id "xs")); id "e"])) (Behaviour (List UI));
  ok "contextual argument" (program [] (unlocated (Apply (fn "xs" (List UI) (builtin Builtin.Column [id "xs"]), unlocated (List_literal []))))) UI;
  expect_errors "first branch has no context" (program [] (unlocated (If (bool false, unlocated (List_literal []), unlocated (List_literal [builtin Builtin.Text [string "a"]]))))) ["empty list"];
  expect_errors "multiple operands" (program [] (unlocated (Binary (Add, bool false, bool true)))) ["Left operand"; "Right operand"];
  expect_errors "list independent items" (program [] (builtin Builtin.Column [unlocated (List_literal [int 1; bool true])])) ["List item 1"; "List item 2"];
  expect_errors "list recovery" (program [] (unlocated (List_literal [id "missing"; int 1; bool true]))) ["unbound variable: missing"; "List item 3 expects Int"];
  expect_errors "list reactive recovery" (program [ev] (unlocated (List_literal [id "missing"; id "e"; int 1; bool true]))) ["unbound variable: missing"; "plain type"; "List item 4 expects Int"];
  expect_errors "unknown parent kind" (program [] (builtin Builtin.Map [id "missing"; int 1])) ["unbound variable: missing"; "expects a Behaviour"];
  expect_errors "unknown binding" (program [let_ "bad" (id "missing")] (unlocated (Binary (Add, id "bad", bool true)))) ["unbound variable: missing"; "Right operand"];
  expect_errors "forward event" (program [let_ "x" (id "e"); ev] (id "x")) ["event used before declaration"];
  expect_errors "rebound event" (program [ev; let_ "e" (bool true)] (id "e")) ["event name rebound"];
  expect_errors "duplicate event" (program [ev; ev] (int 1)) ["duplicate event"];
  expect_errors "duplicate invalid payload" (program [ev; event "e" UI] (id "e")) ["duplicate event"; "must have an Int"];
  expect_errors "event payload" (program [event "wrong" (List Int)] (id "wrong")) ["must have an Int"];
  expect_errors "button alias" (program (declarations @ [let_ "alias" (id "click")]) (builtin Builtin.Button [string "go"; id "alias"])) ["declared Unit event"];
  expect_errors "reactive lambda" (program declarations (fn "n" Int (builtin Builtin.Hold [id "n"; id "e"]))) ["cannot appear inside a function body"];
  expect_errors "show argument" (program [] (builtin Builtin.Show [bool true])) ["Argument 1 of show"];
  expect_errors "text argument" (program [] (builtin Builtin.Text [int 1])) ["Argument 1 of text"];
  expect_errors "row argument" (program [] (builtin Builtin.Row [int 1])) ["Argument 1 of row"];
  expect_errors "dyn argument" (program [] (builtin Builtin.Dyn [int 1])) ["Argument 1 of dyn"];
  expect_errors "map callback" (program declarations (builtin Builtin.Map [int 1; id "held"])) ["expects a plain function"];
  expect_errors "map2 second parent" (program declarations (builtin Builtin.Map2 [plus; id "held"; id "e"])) ["Argument 3 of map2"];
  expect_errors "mapE event" (program declarations (builtin Builtin.MapE [inc; id "held"])) ["Argument 2 of mapE"];
  expect_errors "hold seed" (program declarations (builtin Builtin.Hold [bool true; id "e"])) ["Argument 1 of hold"];
  expect_errors "reactive list item" (program declarations (unlocated (List_literal [id "e"; int 1]))) ["plain type"];
  expect_errors "invalid annotation recovery" (program [Let (unlocated "x", Option.map unlocated (Some (List (Event Int))), int 1)] (unlocated (Binary (Add, id "x", int 2)))) ["Invalid annotation"];
  expect_errors "filter result" (program declarations (builtin Builtin.FilterE [inc; id "e"])) ["callback result"];
  expect_errors "merge unknown callback incompatible events" (program (declarations @ [event "flag" Bool]) (builtin Builtin.MergeWith [id "missing"; id "e"; id "flag"])) ["unbound variable: missing"; "Argument 3 of mergeWith payload expects Int"];
  expect_errors "merge unknown callback compatible events" (program declarations (builtin Builtin.MergeWith [id "missing"; id "e"; id "e"])) ["unbound variable: missing"];
  expect_errors "merge unknown callback invalid event" (program declarations (builtin Builtin.MergeWith [id "missing"; int 1; id "e"])) ["unbound variable: missing"; "expects an Event"];
  expect_errors "merge callback" (program declarations (builtin Builtin.MergeWith [fn "a" Int (fn "b" Bool (id "a")); id "e"; id "e"])) ["second parameter"];
  expect_errors "fold seed" (program declarations (builtin Builtin.Fold [bool true; plus; id "e"])) ["Argument 1 of fold"];
  expect_errors "snapshot callback" (program declarations (builtin Builtin.Snapshot [fn "a" Bool (fn "b" Int (id "b")); id "e"; id "held"])) ["callback event parameter"];
  expect_errors "annotation" (program [Let (unlocated "x", Option.map unlocated (Some Bool), int 1)] (id "x")) ["Binding x expects Bool"];
  expect_errors "equality" (program [] (unlocated (Binary (Equal, unlocated (Literal Unit_literal), int 1)))) ["Equality supports"];
  expect_errors "equality unknown left" (program [] (unlocated (Binary (Equal, id "missing", unlocated (Literal Unit_literal))))) ["unbound variable: missing"; "right operand has type Unit"];
  expect_errors "equality invalid operands" (program [] (unlocated (Binary (Equal, unlocated (Literal Unit_literal), unlocated (Literal Unit_literal))))) ["left operand has type Unit"; "right operand has type Unit"];
  expect_errors "equality mismatch" (program [] (unlocated (Binary (Equal, int 1, bool true)))) ["Right operand of == expects Int"];
  (match Check.check (program [] (id "missing")) with
   | Error message when contains message "unbound variable: missing" -> ()
   | _ -> failwith "legacy checker wrapper")


let () =
  let source = "let x : Bool = 1
render x" in
  let parsed = parse source in
  match errors parsed with
  | [diagnostic] ->
      let slice span =
        String.sub source span.start_pos.Lexing.pos_cnum
          (span.end_pos.Lexing.pos_cnum - span.start_pos.Lexing.pos_cnum) in
      assert (diagnostic.kind = Check.Type_mismatch);
      assert (diagnostic.expected = Some Bool && diagnostic.actual = Some Int);
      assert (Option.map slice diagnostic.span = Some "1");
      (match diagnostic.related with
       | [reference] -> assert (slice reference.span = "Bool")
       | _ -> failwith "annotation reference")
  | _ -> failwith "annotation diagnostic"

let () =
  let slice source span =
    String.sub source span.start_pos.Lexing.pos_cnum
      (span.end_pos.Lexing.pos_cnum - span.start_pos.Lexing.pos_cnum) in
  let check source expected_value expected_annotation =
    match errors (parse source) with
    | [d] ->
        assert (d.kind = Check.Type_mismatch && d.expected = Some Bool && d.actual = Some Int);
        assert (Option.map (slice source) d.span = Some expected_value);
        (match d.related with
         | [r] -> assert (slice source r.span = expected_annotation)
         | _ -> failwith "missing annotation location")
    | _ -> failwith "expected one mismatch"
  in
  check "render let x : Bool = 1 in x" "1" "Bool";
  check "let x : Bool = if true then 1 else false\nrender x" "1" "Bool";
  check "let x : Bool = if true then false else 1\nrender x" "1" "Bool";
  check "let x : List Bool = [false; 1]\nrender x" "1" "List Bool";
  let unrelated = errors (parse "let x : Bool = missing\nrender x") in
  (match unrelated with
   | [d] -> assert (d.kind = Check.Unbound_variable && d.related = [])
   | _ -> failwith "unexpected diagnostics for missing name");
  let source = "let x : List Bool = [1; 2]\nrender x" in
  let multiple = errors (parse source) in
  (match multiple with
   | [a; b] ->
       assert (a.expected = Some Bool && a.actual = Some Int);
       assert (b.expected = Some Bool && b.actual = Some Int);
       assert (Option.map (slice source) a.span = Some "1");
       assert (Option.map (slice source) b.span = Some "2")
   | _ -> failwith "expected two independent errors");
  (match errors (program [Let (unlocated "x", Some (unlocated Bool), int 1)] (id "x")) with
   | [d] ->
       assert (d.kind = Check.Type_mismatch && d.expected = Some Bool && d.actual = Some Int);
       assert (d.span = None && d.related = [])
   | _ -> failwith "unlocated annotation diagnostic")

let () =
  let source = "let a = 1\nlet b : Bool = 2\nrender b" in
  let program = parse ~filename:"fallback.ui" source in
  let slice span = String.sub source span.start_pos.Lexing.pos_cnum
      (span.end_pos.Lexing.pos_cnum - span.start_pos.Lexing.pos_cnum) in
  match errors program with
  | [diagnostic] ->
      assert (Option.map slice diagnostic.span = Some "2");
      (match diagnostic.related with
       | [reference] ->
           assert (slice reference.span = "Bool");
           assert (reference.span.start_pos.pos_fname = "fallback.ui");
           assert (reference.span.start_pos.pos_lnum = 2)
       | _ -> failwith "fallback annotation location")
  | _ -> failwith "fallback diagnostic"

let () =
  expect_errors "invalid builtin arity recovery"
    (program [] (builtin Builtin.Show [id "missing"; int 1]))
    ["Invalid application of built-in show"; "unbound variable: missing"]
