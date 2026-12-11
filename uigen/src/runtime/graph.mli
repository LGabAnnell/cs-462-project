module Node_set : Set.S with type elt = int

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
type t
(* Nodes and sources are returned in allocation and declaration order. *)
val nodes : t -> node list
val find_node : t -> node_id -> node option
val sources : t -> source list
val find_source : t -> string -> source option
val is_event : node_kind -> bool
val parents : node_kind -> node_id list
val empty : t
(* IDs must be nonnegative and increase with each insertion. Parents must
   already exist and have lower IDs than their child. *)
val add_node : t -> node_id -> node_kind -> contents -> t
val set_contents : t -> node_id -> contents -> t
val map_contents : (node -> contents) -> t -> t
