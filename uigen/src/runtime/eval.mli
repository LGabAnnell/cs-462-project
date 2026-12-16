(** Values and errors produced by the basic expression evaluator. *)
type parent_kind = Event_parent | Behaviour_parent

type value =
  | VInt of int64 | VBool of bool | VString of string | VUnit
  | VClosure of string * Ast.expression * environment
  | VList of value list
  | VUI of ui
  | VNode of int
and ui = UIText of string | UIButton of string * int | UIColumn of ui list | UIRow of ui list | UIDyn of int
and environment = (string * value) list

type error =
  | Unbound_variable of string
  | Invalid_operands of Ast.binop * value * value
  | Non_boolean_condition of value
  | Non_function_application of value
  | Invalid_builtin_arguments of Builtin.t * value list
  | Invalid_callback of value
  | Invalid_parent of parent_kind * value

(** Evaluate an expression in an environment. Type annotations are ignored. *)
val eval : environment -> Ast.expression -> (value, error) result

(** Evaluate with a handler for every saturated built-in application. *)
val eval_with_builtins :
  (Builtin.t -> value list -> (value, error) result) ->
  environment -> Ast.expression -> (value, error) result

(** Evaluate with access to the source expressions of built-in arguments. *)
val eval_with_located_builtins :
  (Builtin.t -> Ast.expression list -> value list -> (value, error) result) ->
  environment -> Ast.expression -> (value, error) result

val apply_with_builtins : (Builtin.t -> value list -> (value, error) result) -> value -> value list -> (value, error) result

val pure_builtin : Builtin.t -> value list -> (value, error) result
