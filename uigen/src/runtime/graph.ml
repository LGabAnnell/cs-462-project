module Node_set = Set.Make (Int)
module Node_map = Map.Make (Int)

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
type t = { nodes_by_id : node Node_map.t; declared_sources : source list }

let nodes (graph : t) = List.map snd (Node_map.bindings graph.nodes_by_id)
let find_node (graph : t) (id : node_id) = Node_map.find_opt id graph.nodes_by_id
let sources (graph : t) = List.rev graph.declared_sources
let find_source (graph : t) (name : string) =
  List.fold_left (fun found source ->
    if source.name = name then Some source else found) None graph.declared_sources

let is_event (kind : node_kind) = match kind with
  | Source _ | MapE _ | FilterE _ | MergeWith _ | Snapshot _ -> true
  | Map _ | Map2 _ | Fold _ | Hold _ -> false

let empty = { nodes_by_id = Node_map.empty; declared_sources = [] }

let parents (kind : node_kind) = match kind with
  | Source _ -> []
  | Map (_, a) | MapE (_, a) | FilterE (_, a) | Fold (_, a) | Hold a -> [a]
  | Map2 (_, a, b) | MergeWith (_, a, b) | Snapshot (_, a, b) -> [a; b]

let add_node (graph : t) (id : node_id) (kind : node_kind) (contents : contents) =
  let parents = parents kind in
  if id < 0 || (match Node_map.max_binding_opt graph.nodes_by_id with
      | Some (last_id, _) -> id <= last_id
      | None -> false) ||
     List.exists (fun parent -> parent >= id || not (Node_map.mem parent graph.nodes_by_id)) parents
  then invalid_arg "Graph.add_node: invalid node ordering";
  let nodes = List.fold_left (fun nodes parent ->
    let node = Node_map.find parent nodes in
    Node_map.add parent { node with dependents = Node_set.add id node.dependents } nodes)
    graph.nodes_by_id parents in
  let nodes_by_id = Node_map.add id { id; kind; contents; dependents = Node_set.empty } nodes in
  let declared_sources = match kind with
    | Source (name, payload_type) -> { name; payload_type; id } :: graph.declared_sources
    | _ -> graph.declared_sources in
  { nodes_by_id; declared_sources }

let set_contents (graph : t) (id : node_id) (contents : contents) =
  let node = Node_map.find id graph.nodes_by_id in
  { graph with nodes_by_id = Node_map.add id { node with contents } graph.nodes_by_id }

let map_contents (f : node -> contents) (graph : t) =
  let nodes_by_id = Node_map.map (fun node ->
    let contents = f node in
    if contents == node.contents then node else { node with contents }) graph.nodes_by_id in
  { graph with nodes_by_id }
