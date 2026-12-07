exception Runtime_error of string
val initialize : Graph.t -> Graph.Node_set.t -> Graph.t
val tick : Graph.t -> (Graph.node_id * Eval.value) list -> Graph.t
val unchanged : Eval.value -> Eval.value -> bool
