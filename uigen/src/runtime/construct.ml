module Node_set = Set.Make (Int)
module Node_map = Map.Make (Int)
module String_set = Set.Make (String)

type node_id = int

type node_kind =
  | Source of string * Ast.typ
  | Map of Eval.value * node_id
  | Map2 of Eval.value * node_id * node_id
  | MapE of Eval.value * node_id
  | FilterE of Eval.value * node_id
  | MergeWith of Eval.value * node_id * node_id
  | Fold of Eval.value * node_id
  | Hold of node_id
  | Snapshot of Eval.value * node_id * node_id

type contents = Uninitialized | No_occurrence | Value of Eval.value

type node = {
  id : node_id;
  kind : node_kind;
  contents : contents;
  dependents : Node_set.t;
}

type source = { name : string; payload_type : Ast.typ; id : node_id }
type graph = { nodes_by_id : node Node_map.t; declared_sources : source list }
type construction = { graph : graph; dirty : Node_set.t; value : Eval.value }
type error = Duplicate_source of string | Evaluation_error of Eval.error

let nodes graph = List.map snd (Node_map.bindings graph.nodes_by_id)
let find_node graph id = Node_map.find_opt id graph.nodes_by_id
let sources graph = graph.declared_sources
let find_source graph name = List.find_opt (fun source -> source.name = name) graph.declared_sources

let is_event = function
  | Source _ | MapE _ | FilterE _ | MergeWith _ | Snapshot _ -> true
  | Map _ | Map2 _ | Fold _ | Hold _ -> false

let pure_builtin builtin args =
  let invalid () = Error (Eval.Invalid_builtin_arguments (builtin,args)) in
  let ui_list values =
    let rec loop = function
      | [] -> Some []
      | Eval.VUI ui :: rest -> Option.map (fun xs -> ui::xs) (loop rest)
      | _ -> None
    in loop values
  in
  match builtin,args with
  | Builtin.Show, [Eval.VInt n] -> Ok (Eval.VString (string_of_int n))
  | Builtin.Text, [Eval.VString s] -> Ok (Eval.VUI (Eval.UIText s))
  | Builtin.Button, [Eval.VString s; Eval.VNode id] -> Ok (Eval.VUI (Eval.UIButton (s,id)))
  | Builtin.Dyn, [Eval.VNode id] -> Ok (Eval.VUI (Eval.UIDyn id))
  | (Builtin.Row | Builtin.Column), [Eval.VList values] ->
      (match ui_list values with
       | Some values -> Ok (Eval.VUI (if builtin = Builtin.Row then Eval.UIRow values else Eval.UIColumn values))
       | None -> invalid ())
  | (Builtin.Show | Builtin.Text | Builtin.Button | Builtin.Column | Builtin.Row | Builtin.Dyn | Builtin.Map | Builtin.Map2 | Builtin.MapE | Builtin.FilterE | Builtin.MergeWith | Builtin.Fold | Builtin.Hold | Builtin.Snapshot), _ -> invalid ()


let run program =
  let store = ref Node_map.empty in
  let next_id = ref 0 in
  let dirty = ref Node_set.empty in
  let declared_sources = ref [] in
  let source_names = ref String_set.empty in
  (* Validate all parents before changing the store, then register distinct parents. *)
  let allocate parents make_kind contents initially_dirty =
    let rec validate ids = function
      | [] -> Ok (List.rev ids)
      | (expected, value) :: rest ->
          (match value with
           | Eval.VNode id ->
               (match Node_map.find_opt id !store with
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
        store := Node_map.add id { id; kind; contents; dependents = Node_set.empty } !store;
        List.iter (fun parent ->
          let node = Node_map.find parent !store in
          store := Node_map.add parent
              { node with dependents = Node_set.add id node.dependents } !store)
          (Node_set.elements (List.fold_left (fun set id -> Node_set.add id set) Node_set.empty ids));
        if initially_dirty then dirty := Node_set.add id !dirty;
        Ok (Eval.VNode id)
  in
  let callable = function Eval.VClosure _ -> true | _ -> false in
  let apply builtin args =
    let event value = (Eval.Event_parent, value) in
    let behaviour value = (Eval.Behaviour_parent, value) in
    let with_callback callback f =
      if callable callback then f () else Error (Eval.Invalid_callback callback)
    in
    let invalid () = Error (Eval.Invalid_builtin_arguments (builtin, args)) in
    match builtin, args with
    | Builtin.Button, [Eval.VString _; Eval.VNode id] ->
        (match Node_map.find_opt id !store with
         | Some { kind = Source (_, Ast.Unit); _ } -> pure_builtin builtin args
         | _ -> invalid ())
    | Builtin.Dyn, [Eval.VNode id] ->
        (match Node_map.find_opt id !store with
         | Some node when not (is_event node.kind) -> pure_builtin builtin args
         | _ -> invalid ())
    | (Builtin.Show | Builtin.Text | Builtin.Button | Builtin.Column | Builtin.Row | Builtin.Dyn), _ ->
        pure_builtin builtin args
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
    | (Builtin.Map | Builtin.Map2 | Builtin.MapE | Builtin.FilterE | Builtin.MergeWith | Builtin.Fold | Builtin.Hold | Builtin.Snapshot), _ -> assert false
  in
  let builtins = [] in
  let rec collect environment = function
    | [] -> Ok environment
    | Ast.Let _ :: rest -> collect environment rest
    | Ast.Event_declaration (name, payload_type) :: rest ->
        let name = name.value in
        let payload_type = payload_type.value in
        if String_set.mem name !source_names then
          Error (Duplicate_source name)
        else
          match allocate [] (fun _ -> Source (name, payload_type)) No_occurrence false with
          | Ok (Eval.VNode id as value) ->
              source_names := String_set.add name !source_names;
              declared_sources := { name; payload_type; id } :: !declared_sources;
              collect ((name, value) :: environment) rest
          | _ -> assert false
  in
  let evaluate environment expression =
    Result.map_error (fun error -> Evaluation_error error)
      (Eval.eval_with_builtins apply environment expression)
  in
  let rec declarations environment = function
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
      | Ok value -> Ok { graph = { nodes_by_id = !store; declared_sources = List.rev !declared_sources };
                         dirty = !dirty; value }

exception Runtime_error of string

let rec unchanged a b =
  match a, b with
  | Eval.VInt a, Eval.VInt b -> a = b
  | Eval.VBool a, Eval.VBool b -> a = b
  | Eval.VString a, Eval.VString b -> a = b
  | Eval.VUnit, Eval.VUnit -> true
  | Eval.VNode a, Eval.VNode b -> a = b
  | Eval.VList a, Eval.VList b -> List.length a = List.length b && List.for_all2 unchanged a b
  | Eval.VUI a, Eval.VUI b -> unchanged_ui a b
  | _ -> false
and unchanged_ui a b =
  match a,b with
  | Eval.UIText a, Eval.UIText b -> a = b
  | Eval.UIButton (s,a), Eval.UIButton (t,b) -> s = t && a = b
  | Eval.UIDyn a, Eval.UIDyn b -> a = b
  | Eval.UIColumn a, Eval.UIColumn b | Eval.UIRow a, Eval.UIRow b ->
      List.length a = List.length b && List.for_all2 unchanged_ui a b
  | _ -> false


let apply fn arguments =
  match Eval.apply_with_builtins pure_builtin fn arguments with
  | Ok value -> value
  | Error _ -> raise (Runtime_error "callback evaluation failed")

let stabilize graph initial_dirty =
  let store = ref graph.nodes_by_id in
  let dirty = ref initial_dirty in
  let last = ref (-1) in
  let node id = match Node_map.find_opt id !store with
    | Some node -> node | None -> raise (Runtime_error "missing graph node") in
  let value id = match (node id).contents with
    | Value value -> value | _ -> raise (Runtime_error "missing parent occurrence or value") in
  let occurrence id = match (node id).contents with
    | Value value -> Some value | No_occurrence -> None
    | Uninitialized -> raise (Runtime_error "uninitialized event") in
  let as_contents = function Some value -> Value value | None -> No_occurrence in
  while not (Node_set.is_empty !dirty) do
    let id = Node_set.min_elt !dirty in
    if id <= !last then raise (Runtime_error "node recomputed during stabilization");
    last := id;
    dirty := Node_set.remove id !dirty;
    let current = node id in
    let contents, event = match current.kind with
      | Source _ -> raise (Runtime_error "source node became dirty")
      | Map (f,a) -> Value (apply f [value a]), false
      | Map2 (f,a,b) -> Value (apply f [value a; value b]), false
      | Fold (f,e) -> Value (apply f [value id; value e]), false
      | Hold e -> Value (value e), false
      | MapE (f,e) -> Value (apply f [value e]), true
      | FilterE (f,e) ->
          let v = value e in
          (match apply f [v] with
           | Eval.VBool true -> Value v, true
           | Eval.VBool false -> No_occurrence, true
           | _ -> raise (Runtime_error "filter callback did not return Bool"))
      | MergeWith (f,a,b) ->
          let result = match occurrence a, occurrence b with
            | Some a, Some b -> Some (apply f [a;b])
            | Some a, None | None, Some a -> Some a
            | None, None -> None in
          as_contents result, true
      | Snapshot (f,e,b) ->
          let result = Option.map (fun event -> apply f [event; value b]) (occurrence e) in
          as_contents result, true
    in
    let propagate = if event then contents <> No_occurrence else
      match current.contents, contents with
      | Value old, Value next -> not (unchanged old next)
      | _ -> true in
    store := Node_map.add id { current with contents } !store;
    if propagate then dirty := Node_set.union !dirty current.dependents
  done;
  { graph with nodes_by_id = !store }

let initialize construction = stabilize construction.graph construction.dirty

let tick graph occurrences =
  let store = Node_map.map (fun node ->
    if is_event node.kind then { node with contents = No_occurrence } else node) graph.nodes_by_id in
  let store, dirty = List.fold_left (fun (store, dirty) (id,value) ->
    let node = Node_map.find id store in
    match node.kind with
    | Source _ -> Node_map.add id { node with contents = Value value } store, Node_set.union dirty node.dependents
    | _ -> raise (Runtime_error "injected node is not a source")) (store, Node_set.empty) occurrences in
  stabilize { graph with nodes_by_id = store } dirty
