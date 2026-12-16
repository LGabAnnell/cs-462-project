(** Construction of a reactive graph without evaluating its dirty nodes. *)
type construction = { graph : Graph.t; dirty : Graph.Node_set.t; value : Eval.value }
type error = Duplicate_source of string | Evaluation_error of Eval.error
(** Observe the callback expression associated with each successfully allocated callback node. *)
val run : ?on_callback:(Graph.node_id -> Ast.expression -> unit) -> Ast.program -> (construction, error) result
