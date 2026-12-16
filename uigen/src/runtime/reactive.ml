open Graph

exception Runtime_error of string

let rec unchanged (a : Eval.value) (b : Eval.value) =
  match a, b with
  | Eval.VInt a, Eval.VInt b -> a = b
  | Eval.VBool a, Eval.VBool b -> a = b
  | Eval.VString a, Eval.VString b -> a = b
  | Eval.VUnit, Eval.VUnit -> true
  | Eval.VNode a, Eval.VNode b -> a = b
  | Eval.VList a, Eval.VList b -> List.length a = List.length b && List.for_all2 unchanged a b
  | Eval.VUI a, Eval.VUI b -> unchanged_ui a b
  | _ -> false
and unchanged_ui (a : Eval.ui) (b : Eval.ui) =
  match a,b with
  | Eval.UIText a, Eval.UIText b -> a = b
  | Eval.UIButton (s,a), Eval.UIButton (t,b) -> s = t && a = b
  | Eval.UIDyn a, Eval.UIDyn b -> a = b
  | Eval.UIColumn a, Eval.UIColumn b | Eval.UIRow a, Eval.UIRow b ->
      List.length a = List.length b && List.for_all2 unchanged_ui a b
  | _ -> false


let apply (fn : Eval.value) (arguments : Eval.value list) =
  match Eval.apply_with_builtins Eval.pure_builtin fn arguments with
  | Ok value -> value
  | Error _ -> raise (Runtime_error "callback evaluation failed")

let stabilize (graph : Graph.t) (initial_dirty : Graph.Node_set.t) =
  let store = ref graph in
  let dirty = ref initial_dirty in
  let last = ref (-1) in
  let node (id : Graph.node_id) = match Graph.find_node !store id with
    | Some node -> node | None -> raise (Runtime_error "missing graph node") in
  let value (id : Graph.node_id) = match (node id).contents with
    | Value value -> value | _ -> raise (Runtime_error "missing parent occurrence or value") in
  let occurrence (id : Graph.node_id) = match (node id).contents with
    | Value value -> Some value | No_occurrence -> None
    | Uninitialized -> raise (Runtime_error "uninitialized event") in
  let as_contents (value : Eval.value option) = match value with Some value -> Value value | None -> No_occurrence in
  while not (Node_set.is_empty !dirty) do
    (* Graph insertion ensures every parent has a lower ID than its children. *)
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
    store := Graph.set_contents !store id contents;
    if propagate then dirty := Node_set.union !dirty current.dependents
  done;
  !store

let initialize (graph : Graph.t) (dirty : Graph.Node_set.t) = stabilize graph dirty

let tick (graph : Graph.t) (occurrences : (Graph.node_id * Eval.value) list) =
  let store = Graph.map_contents (fun node ->
    if is_event node.kind then No_occurrence else node.contents) graph in
  let store, dirty = List.fold_left (fun (store, dirty) (id,value) ->
    let node = match Graph.find_node store id with Some node -> node | None -> raise Not_found in
    match node.kind with
    | Source _ -> Graph.set_contents store id (Value value), Node_set.union dirty node.dependents
    | _ -> raise (Runtime_error "injected node is not a source")) (store, Node_set.empty) occurrences in
  stabilize store dirty
