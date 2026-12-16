let normalize (n : int64) = Int64.shift_right (Int64.shift_left n 1) 1

open Ast

type parent_kind = Event_parent | Behaviour_parent

type value =
  | VInt of int64 | VBool of bool | VString of string | VUnit
  | VClosure of string * expression * environment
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

let pure_builtin (builtin : Builtin.t) (args : value list) =
  let invalid () = Error (Invalid_builtin_arguments (builtin,args)) in
  let ui_list (values : value list) =
    let rec loop (values : value list) = match values with
      | [] -> Some []
      | VUI ui :: rest -> Option.map (fun xs -> ui::xs) (loop rest)
      | _ -> None
    in loop values
  in
  match builtin,args with
  | Builtin.Show, [VInt n] -> Ok (VString (Int64.to_string n))
  | Builtin.Text, [VString s] -> Ok (VUI (UIText s))
  | Builtin.Button, [VString s; VNode id] -> Ok (VUI (UIButton (s,id)))
  | Builtin.Dyn, [VNode id] -> Ok (VUI (UIDyn id))
  | (Builtin.Row | Builtin.Column), [VList values] ->
      (match ui_list values with
       | Some values -> Ok (VUI (if builtin = Builtin.Row then UIRow values else UIColumn values))
       | None -> invalid ())
  | (Builtin.Show | Builtin.Text | Builtin.Button | Builtin.Column | Builtin.Row | Builtin.Dyn | Builtin.Map | Builtin.Map2 | Builtin.MapE | Builtin.FilterE | Builtin.MergeWith | Builtin.Fold | Builtin.Hold | Builtin.Snapshot), _ -> invalid ()


let lookup (environment : (string * 'a) list) (name : string) =
  match List.assoc_opt name environment with
  | Some value -> Ok value
  | None -> Error (Unbound_variable name)

let eval_binary (op : Ast.binop) (left : value) (right : value) =
  match (op, left, right) with
  | Add, VInt x, VInt y -> Ok (VInt (normalize (Int64.add x y)))
  | Subtract, VInt x, VInt y -> Ok (VInt (normalize (Int64.sub x y)))
  | Multiply, VInt x, VInt y -> Ok (VInt (normalize (Int64.mul x y)))
  | Less_than, VInt x, VInt y -> Ok (VBool (x < y))
  | Concat, VString x, VString y -> Ok (VString (x ^ y))
  | Equal, VInt x, VInt y -> Ok (VBool (x = y))
  | Equal, VBool x, VBool y -> Ok (VBool (x = y))
  | Equal, VString x, VString y -> Ok (VBool (x = y))
  | _ -> Error (Invalid_operands (op, left, right))

let rec eval_with_located_builtins (apply_builtin : Builtin.t -> Ast.expression list -> value list -> (value, error) result)
  (environment : environment)
  (expression : Ast.expression) =
  let eval = eval_with_located_builtins apply_builtin in
  match expression.value with
  | Literal (Integer n) -> Ok (VInt n)
  | Literal (Boolean b) -> Ok (VBool b)
  | Literal (String_literal s) -> Ok (VString s)
  | Literal Unit_literal -> Ok VUnit
  | Identifier name -> lookup environment name
  | Builtin (builtin, expressions) ->
      let rec arguments (values : value list) (remaining : Ast.expression list) = match remaining with
        | [] -> apply_builtin builtin expressions (List.rev values)
        | expression :: rest ->
            match eval environment expression with
            | Error _ as error -> error
            | Ok value -> arguments (value :: values) rest
      in arguments [] expressions
  | Lambda (parameter, _, body) -> Ok (VClosure (parameter.value, body, environment))
  | Apply (fn, argument) ->
      (match eval environment fn with
       | Error _ as error -> error
       | Ok fn_value ->
           match eval environment argument with
           | Error _ as error -> error
           | Ok argument_value ->
               apply_one_with_located_builtins apply_builtin fn_value argument_value)
  | List_literal expressions ->
      let rec eval_elements (values : value list) (expressions : Ast.expression list) = match expressions with
        | [] -> Ok (VList (List.rev values))
        | expression :: rest ->
            match eval environment expression with
            | Error _ as error -> error
            | Ok value -> eval_elements (value :: values) rest
      in
      eval_elements [] expressions
  | Let_in (name, _, bound_expression, body) ->
      (match eval environment bound_expression with
       | Error _ as error -> error
       | Ok value -> eval ((name.value, value) :: environment) body)
  | Binary (op, left, right) ->
      (match eval environment left with
       | Error _ as error -> error
       | Ok left_value ->
           match eval environment right with
           | Error _ as error -> error
           | Ok right_value -> eval_binary op left_value right_value)
  | If (condition, then_branch, else_branch) ->
      (match eval environment condition with
       | Error _ as error -> error
       | Ok (VBool true) -> eval environment then_branch
       | Ok (VBool false) -> eval environment else_branch
       | Ok value -> Error (Non_boolean_condition value))

and apply_one_with_located_builtins
    (apply_builtin : Builtin.t -> Ast.expression list -> value list -> (value, error) result)
    (fn : value) (argument : value) =
  match fn with
  | VClosure (parameter, body, environment) ->
      eval_with_located_builtins apply_builtin ((parameter, argument) :: environment) body
  | _ -> Error (Non_function_application fn)

let eval_with_builtins apply_builtin =
  eval_with_located_builtins (fun builtin _ values -> apply_builtin builtin values)

let eval = eval_with_builtins pure_builtin

let apply_with_builtins (apply_builtin : Builtin.t -> value list -> (value, error) result) (fn : value)
  (arguments : value list) =
  List.fold_left (fun result argument ->
    match result with
    | Error _ as error -> error
    | Ok fn -> apply_one_with_located_builtins
        (fun builtin _ values -> apply_builtin builtin values) fn argument) (Ok fn) arguments
