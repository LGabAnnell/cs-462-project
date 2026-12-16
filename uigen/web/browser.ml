open Uigen
open Js_of_ocaml

let state = ref None
let tick = ref 0

let message text = failwith text

let protect f =
  try Js.string (f ()) with
  | Failure text | Reactive.Runtime_error text -> Js.string ("ERROR: " ^ text)
  | exn -> Js.string ("ERROR: " ^ Printexc.to_string exn)

let frame graph ui = Html.render ~pretty:false graph ui

let start source = protect (fun () ->
  let source = Js.to_string source in
  let program = match Parse.program ~filename:"<browser>" source with
    | Ok p -> p
    | Error e ->
        let p = e.span.start_pos in
        let detail = match e.kind with Parse.Syntax_error -> "syntax error" | Parse.Lexical_error s -> s in
        message (Printf.sprintf "%d:%d: %s" p.Lexing.pos_lnum (p.Lexing.pos_cnum - p.Lexing.pos_bol + 1) detail) in
  (match Check.check_all ~require_ui:true program with
   | Ok _ -> ()
   | Error diagnostics -> message (String.concat "\n" (List.map (fun (d : Check.diagnostic) ->
       match d.span with
       | None -> d.message
       | Some span ->
           let p = span.start_pos in
           Printf.sprintf "%d:%d: %s" p.Lexing.pos_lnum
             (p.Lexing.pos_cnum - p.Lexing.pos_bol + 1) d.message) diagnostics)));
  let callbacks = Hashtbl.create 16 in
  let on_callback id (expression : Ast.expression) =
    match expression.span with
    | None -> ()
    | Some span ->
        let start = span.start_pos.Lexing.pos_cnum in
        let finish = span.end_pos.Lexing.pos_cnum in
        if start >= 0 && finish >= start && finish <= String.length source then
          Hashtbl.replace callbacks id (String.sub source start (finish - start)) in
  let construction = match Construct.run ~on_callback program with
    | Ok c -> c
    | Error (Construct.Duplicate_source name) -> message ("duplicate event: " ^ name)
    | Error (Construct.Evaluation_error _) -> message "construction failed" in
  let graph = Reactive.initialize construction.graph construction.dirty in
  let ui = match construction.value with Eval.VUI ui -> ui | _ -> message "render is not UI" in
  let output = frame graph ui in
  state := Some (graph, ui, callbacks);
  tick := 0;
  output)

let sources () =
  let sources = match !state with None -> [] | Some (graph, _, _) -> Graph.sources graph in
  let item (source : Graph.source) =
    let typ = match source.payload_type with Ast.Unit -> "Unit" | Ast.Int -> "Int" | Ast.Bool -> "Bool" | Ast.String -> "String" | _ -> "" in
    Js.Unsafe.obj [| "name", Js.Unsafe.inject (Js.string source.name); "type", Js.Unsafe.inject (Js.string typ) |] in
  Js.array (Array.of_list (List.map item sources))

let dispatch name payload = protect (fun () ->
  let graph, ui, callbacks = match !state with Some s -> s | None -> message "no program loaded" in
  let name = Js.to_string name in
  let source = match Graph.find_source graph name with Some s -> s | None -> message ("unknown event: " ^ name) in
  let text = Js.to_string payload in
  let value = match source.payload_type with
    | Ast.Unit -> Eval.VUnit
    | Ast.String -> Eval.VString text
    | Ast.Bool -> (match text with "true" -> Eval.VBool true | "false" -> Eval.VBool false | _ -> message "expected a boolean")
    | Ast.Int ->
        let length = String.length text in
        let first = if length > 0 && (text.[0] = '-' || text.[0] = '+') then 1 else 0 in
        if first = length || not (String.for_all (fun c -> c >= '0' && c <= '9') (String.sub text first (length - first))) then
          message "expected an integer";
        let n = try Int64.of_string text with Failure _ -> message "integer out of range" in
        if n < Int64.neg (Int64.shift_left 1L 62) || n > Int64.pred (Int64.shift_left 1L 62) then
          message "integer out of range";
        Eval.VInt n
    | _ -> message "unsupported event type" in
  let next = Reactive.tick graph [source.id, value] in
  let output = frame next ui in
  state := Some (next, ui, callbacks);
  incr tick;
  output)

let graph_snapshot () =
  let nodes, callbacks = match !state with
    | None -> [], Hashtbl.create 0
    | Some (graph, _, callbacks) -> Graph.nodes graph, callbacks in
  let node (n : Graph.node) =
    let label, parents = Graph_display.kind_and_parents n.kind in
    let event = Graph.is_event n.kind in
    let active = event && (match n.contents with Graph.Value _ -> true | _ -> false) in
    let contents = match n.contents with
      | Graph.Uninitialized -> "Uninitialized"
      | Graph.No_occurrence -> "No occurrence"
      | Graph.Value value -> Graph_display.string_of_value value in
    Js.Unsafe.obj [|
      "id", Js.Unsafe.inject n.id;
      "label", Js.Unsafe.inject (Js.string label);
      "parents", Js.Unsafe.inject (Js.array (Array.of_list parents));
      "callback", Js.Unsafe.inject (match Hashtbl.find_opt callbacks n.id with
        | Some text -> Js.some (Js.string text)
        | None -> Js.null);
      "kind", Js.Unsafe.inject (Js.string (if event then "event" else "behaviour"));
      "active", Js.Unsafe.inject (Js.bool active);
      "contents", Js.Unsafe.inject (Js.string contents)
    |] in
  Js.Unsafe.obj [| "tick", Js.Unsafe.inject !tick;
    "nodes", Js.Unsafe.inject (Js.array (Array.of_list (List.map node nodes))) |]

let () =
  Js.Unsafe.set Js.Unsafe.global "uigen" (Js.Unsafe.obj [|
    "start", Js.Unsafe.inject (Js.wrap_callback start);
    "sources", Js.Unsafe.inject (Js.wrap_callback sources);
    "graph", Js.Unsafe.inject (Js.wrap_callback graph_snapshot);
    "dispatch", Js.Unsafe.inject (Js.wrap_callback dispatch)
  |]);
  ignore (Js.Unsafe.fun_call (Js.Unsafe.get Js.Unsafe.global "uigenReady") [||])
