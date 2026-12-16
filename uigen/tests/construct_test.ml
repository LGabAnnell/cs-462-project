open Uigen
open Ast
open Construct
open Graph
open Reactive

let id x = unlocated (Identifier x)
let int n = unlocated (Literal (Integer (Int64.of_int n)))
let app name args = unlocated (Builtin (name, args))
let let_ name expression = Let (unlocated name, None, expression)
let fn name body = unlocated (Lambda (unlocated name, unlocated Int, body))
let check condition message = if not condition then failwith message
let node graph id = Option.get (find_node graph id)
let value graph id = (node graph id).contents

let () =
  let program = { declarations = [
    Event_declaration (unlocated "reading", unlocated Int); Event_declaration (unlocated "capture", unlocated Unit);
    let_ "current" (app Builtin.Hold [int 0; id "reading"]);
    let_ "twice" (app Builtin.Map [fn "x" (unlocated (Binary (Multiply,id "x",int 2))); id "current"]);
    let_ "sum" (app Builtin.Map2 [fn "x" (fn "y" (unlocated (Binary (Add,id "x",id "y")))); id "current"; id "twice"]);
    let_ "sample" (app Builtin.Snapshot [unlocated (Lambda (unlocated "u", unlocated Unit, fn "x" (id "x"))); id "capture"; id "sum"]);
    let_ "saved" (app Builtin.Hold [int 0; id "sample"])
  ]; render = id "saved" } in
  let initial = match run program with Ok value -> value | Error _ -> failwith "construction" in
  check (value initial.graph 3 = Uninitialized) "map remains uninitialized";
  check (Node_set.mem 3 initial.dirty && Node_set.mem 4 initial.dirty) "initial dirty maps";
  List.iter (fun (node : Graph.node) ->
    Node_set.iter (fun child -> check (node.id < child) "parent ID precedes child") node.dependents)
    (nodes initial.graph);
  let graph = initialize initial.graph initial.dirty in
  check (value graph 4 = Value (Eval.VInt 0L)) "initialization";
  let graph = tick graph [0,Eval.VInt 4L; 1,Eval.VUnit] in
  check (value graph 3 = Value (Eval.VInt 8L)) "map";
  check (value graph 4 = Value (Eval.VInt 12L)) "diamond update";
  check (value graph 5 = Value (Eval.VInt 12L)) "snapshot uses same-tick value";
  check (value graph 6 = Value (Eval.VInt 12L)) "hold snapshot";
  let graph = tick graph [0,Eval.VInt 5L] in
  check (value graph 4 = Value (Eval.VInt 15L)) "behaviour update";
  check (value graph 5 = No_occurrence) "snapshot without event";
  check (value graph 6 = Value (Eval.VInt 12L)) "hold retains value";
  let graph = tick graph [] in
  check (value graph 6 = Value (Eval.VInt 12L)) "idle tick";
  check (unchanged (Eval.VList [Eval.VInt 1L]) (Eval.VList [Eval.VInt 1L])) "structural equality";
  let closure = Eval.VClosure ("x", id "x", []) in
  check (not (unchanged (Eval.VList [closure]) (Eval.VList [closure]))) "closure propagation"

let () =
  let error program predicate =
    match run program with
    | Error error when predicate error -> ()
    | _ -> failwith "expected construction error" in
  let source = Event_declaration (unlocated "e", unlocated Unit) in
  let program render = { declarations = [source]; render } in
  error (program (app Builtin.MapE [int 0; id "e"]))
    (function Evaluation_error (Eval.Invalid_callback (Eval.VInt 0L)) -> true | _ -> false);
  error (program (app Builtin.Map [fn "x" (id "x"); id "e"]))
    (function Evaluation_error (Eval.Invalid_parent (Eval.Behaviour_parent, Eval.VNode 0)) -> true | _ -> false);
  error (program (app Builtin.Button [unlocated (Literal (String_literal "bad")); int 0]))
    (function Evaluation_error (Eval.Invalid_builtin_arguments _) -> true | _ -> false);
  error (program (app Builtin.Dyn [id "e"]))
    (function Evaluation_error (Eval.Invalid_builtin_arguments _) -> true | _ -> false);
  let render = app Builtin.Column [unlocated (List_literal [
    app Builtin.Row [unlocated (List_literal [app Builtin.Text [app Builtin.Show [int 42]]])];
    app Builtin.Button [unlocated (Literal (String_literal "Go")); id "e"]])] in
  let result = match run (program render) with Ok result -> result | Error _ -> failwith "UI construction" in
  check (result.value = Eval.VUI (Eval.UIColumn [Eval.UIRow [Eval.UIText "42"]; Eval.UIButton ("Go",0)])) "UI constructors"

let () =
  let reject graph id kind =
    match Graph.add_node graph id kind No_occurrence with
    | _ -> failwith "expected invalid graph insertion"
    | exception Invalid_argument _ -> () in
  reject Graph.empty 1 (Hold 0);
  let graph = Graph.add_node Graph.empty 0 (Source ("e", Unit)) No_occurrence in
  reject graph 1 (Hold 2);
  reject graph 0 (Source ("duplicate", Unit));
  reject Graph.empty (-1) (Source ("negative", Unit))

let () =
  let source = "event e : Int\n\
                let named = fn (x : Int) -> x\n\
                let initial = hold 0 e\n\
                let mapped = map named initial\n\
                let doubled = map2 (fn (x : Int) -> fn (y : Int) -> x + y) mapped mapped\n\
                let total = fold 0 (fn (a : Int) -> fn (b : Int) -> a + b) e\n\
                render total" in
  let program = match Parse.program ~filename:"<test>" source with
    | Ok program -> program
    | Error _ -> failwith "parse callback test" in
  let callbacks = ref [] in
  let on_callback id (expression : Ast.expression) =
    let span = Option.get expression.span in
    let start = span.start_pos.Lexing.pos_cnum in
    let length = span.end_pos.Lexing.pos_cnum - start in
    callbacks := (id, String.sub source start length) :: !callbacks in
  let construction = match run ~on_callback program with
    | Ok construction -> construction
    | Error _ -> failwith "construct callback test" in
  check (List.rev !callbacks = [
    2, "named";
    3, "fn (x : Int) -> fn (y : Int) -> x + y";
    4, "fn (a : Int) -> fn (b : Int) -> a + b"
  ]) "callback expressions and node IDs";
  check (parents (node construction.graph 3).kind = [2; 2]) "repeated input IDs"
