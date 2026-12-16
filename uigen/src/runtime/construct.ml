open Graph
module String_set = Set.Make (String)

type construction = { graph : Graph.t; dirty : Node_set.t; value : Eval.value }
type error = Duplicate_source of string | Evaluation_error of Eval.error

let run ?(on_callback = fun _ _ -> ()) (program : Ast.program) =
  let store = ref Graph.empty in
  let next_id = ref 0 in
  let dirty = ref Node_set.empty in
  let source_names = ref String_set.empty in
  (* Validate all parents before changing the store, then register distinct parents. *)
  let allocate (parents : (Eval.parent_kind * Eval.value) list)
    (make_kind : node_id list -> node_kind)
    (contents : contents)
    (initially_dirty : bool) =
    let rec validate (ids : node_id list) (parents : (Eval.parent_kind * Eval.value) list) = match parents with
      | [] -> Ok (List.rev ids)
      | (expected, value) :: rest ->
          (match value with
           | Eval.VNode id ->
               (match Graph.find_node !store id with
                | Some node when is_event node.kind = (expected = Eval.Event_parent) ->
                    validate (id :: ids) rest
                | _ -> Error (Eval.Invalid_parent (expected, value)))
           | _ -> Error (Eval.Invalid_parent (expected, value)))
    in
    match validate [] parents with
    | Error _ as error -> error
    | Ok ids ->
        let id = !next_id in
        incr next_id;
        let kind = make_kind ids in
        store := Graph.add_node !store id kind contents;
        if initially_dirty then dirty := Node_set.add id !dirty;
        Ok (Eval.VNode id)
  in
  let callable (value : Eval.value) = match value with Eval.VClosure _ -> true | _ -> false in
  let apply (builtin : Builtin.t) (expressions : Ast.expression list) (args : Eval.value list) =
    let event (value : Eval.value) = (Eval.Event_parent, value) in
    let behaviour (value : Eval.value) = (Eval.Behaviour_parent, value) in
    let with_callback (callback : Eval.value) (f : unit -> ('a, Eval.error) result) =
      if callable callback then f () else Error (Eval.Invalid_callback callback)
    in
    let invalid () = Error (Eval.Invalid_builtin_arguments (builtin, args)) in
    let result = match builtin, args with
    | Builtin.Button, [Eval.VString _; Eval.VNode id] ->
        (match Graph.find_node !store id with
         | Some { kind = Source (_, Ast.Unit); _ } -> Eval.pure_builtin builtin args
         | _ -> invalid ())
    | Builtin.Dyn, [Eval.VNode id] ->
        (match Graph.find_node !store id with
         | Some node when not (is_event node.kind) -> Eval.pure_builtin builtin args
         | _ -> invalid ())
    | (Builtin.Show | Builtin.Text | Builtin.Button | Builtin.Column | Builtin.Row | Builtin.Dyn), _ ->
        Eval.pure_builtin builtin args
    | Builtin.Map, [f; b] -> with_callback f (fun () ->
        allocate [behaviour b] (function [b] -> Map (f, b) | _ -> assert false) Uninitialized true)
    | Builtin.Map2, [f; b1; b2] -> with_callback f (fun () ->
        allocate [behaviour b1; behaviour b2]
          (function [b1; b2] -> Map2 (f, b1, b2) | _ -> assert false) Uninitialized true)
    | Builtin.MapE, [f; e] -> with_callback f (fun () ->
        allocate [event e] (function [e] -> MapE (f, e) | _ -> assert false) No_occurrence false)
    | Builtin.FilterE, [f; e] -> with_callback f (fun () ->
        allocate [event e] (function [e] -> FilterE (f, e) | _ -> assert false) No_occurrence false)
    | Builtin.MergeWith, [f; e1; e2] -> with_callback f (fun () ->
        allocate [event e1; event e2]
          (function [e1; e2] -> MergeWith (f, e1, e2) | _ -> assert false) No_occurrence false)
    | Builtin.Fold, [seed; f; e] -> with_callback f (fun () ->
        allocate [event e] (function [e] -> Fold (f, e) | _ -> assert false) (Value seed) false)
    | Builtin.Hold, [seed; e] ->
        allocate [event e] (function [e] -> Hold e | _ -> assert false) (Value seed) false
    | Builtin.Snapshot, [f; e; b] -> with_callback f (fun () ->
        allocate [event e; behaviour b]
          (function [e; b] -> Snapshot (f, e, b) | _ -> assert false) No_occurrence false)
    | (Builtin.Map | Builtin.Map2 | Builtin.MapE | Builtin.FilterE | Builtin.MergeWith | Builtin.Fold | Builtin.Hold | Builtin.Snapshot), _ -> assert false in
    (match builtin, expressions, result with
     | (Builtin.Map | Builtin.Map2 | Builtin.MapE | Builtin.FilterE | Builtin.MergeWith | Builtin.Snapshot), callback :: _, Ok (Eval.VNode id)
     | Builtin.Fold, _ :: callback :: _, Ok (Eval.VNode id) -> on_callback id callback
     | _ -> ());
    result
  in
  let builtins = [] in
  let rec collect (environment : Eval.environment) (items : Ast.declaration list) = match items with
    | [] -> Ok environment
    | Ast.Let _ :: rest -> collect environment rest
    | Ast.Event_declaration (name, payload_type) :: rest ->
        let name = name.value in
        let payload_type = payload_type.value in
        if String_set.mem name !source_names then
          Error (Duplicate_source name)
        else
          match allocate [] (fun _ -> Source (name, payload_type)) No_occurrence false with
          | Ok (Eval.VNode _ as value) ->
              source_names := String_set.add name !source_names;
              collect ((name, value) :: environment) rest
          | _ -> assert false
  in
  let evaluate (environment : Eval.environment) (expression : Ast.expression) =
    Result.map_error (fun error -> Evaluation_error error)
      (Eval.eval_with_located_builtins apply environment expression)
  in
  let rec declarations (environment : Eval.environment) (items : Ast.declaration list) = match items with
    | [] -> evaluate environment program.Ast.render
    | Ast.Event_declaration _ :: rest -> declarations environment rest
    | Ast.Let (name, _, expression) :: rest ->
        match evaluate environment expression with
        | Error _ as error -> error
        | Ok value -> declarations ((name.value, value) :: environment) rest
  in
  match collect builtins program.Ast.declarations with
  | Error _ as error -> error
  | Ok environment ->
      match declarations environment program.Ast.declarations with
      | Error _ as error -> error
      | Ok value -> Ok { graph = !store;
                         dirty = !dirty; value }
