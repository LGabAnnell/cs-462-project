open Ast

type builtin = Show | Text | Button | Column | Row | Dyn | Map | Map2 | MapE | FilterE | MergeWith | Fold | Hold | Snapshot

type parent_kind = Event_parent | Behaviour_parent

type value =
  | VInt of int | VBool of bool | VString of string | VUnit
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
  | Invalid_builtin_arguments of builtin * value list
  | Invalid_callback of value
  | Invalid_parent of parent_kind * value

let lookup environment name =
  match List.assoc_opt name environment with
  | Some value -> Ok value
  | None -> Error (Unbound_variable name)

let eval_binary op left right =
  match (op, left, right) with
  | Add, VInt x, VInt y -> Ok (VInt (x + y))
  | Subtract, VInt x, VInt y -> Ok (VInt (x - y))
  | Multiply, VInt x, VInt y -> Ok (VInt (x * y))
  | Less_than, VInt x, VInt y -> Ok (VBool (x < y))
  | Concat, VString x, VString y -> Ok (VString (x ^ y))
  | Equal, VInt x, VInt y -> Ok (VBool (x = y))
  | Equal, VBool x, VBool y -> Ok (VBool (x = y))
  | Equal, VString x, VString y -> Ok (VBool (x = y))
  | _ -> Error (Invalid_operands (op, left, right))

let builtin_of_name = function
  | "show" -> Show | "text" -> Text | "button" -> Button | "column" -> Column
  | "row" -> Row | "dyn" -> Dyn | "map" -> Map | "map2" -> Map2
  | "mapE" -> MapE | "filterE" -> FilterE | "mergeWith" -> MergeWith
  | "fold" -> Fold | "hold" -> Hold | "snapshot" -> Snapshot
  | name -> invalid_arg ("unknown builtin: " ^ name)

let rec eval_with_builtins apply_builtin environment expression =
  let eval = eval_with_builtins apply_builtin in
  match expression.value with
  | Literal (Integer n) -> Ok (VInt n)
  | Literal (Boolean b) -> Ok (VBool b)
  | Literal (String_literal s) -> Ok (VString s)
  | Literal Unit_literal -> Ok VUnit
  | Identifier name -> lookup environment name
  | Builtin (name, expressions) ->
      let rec arguments values = function
        | [] -> apply_builtin (builtin_of_name name) (List.rev values)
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
               apply_one_with_builtins apply_builtin fn_value argument_value)
  | List_literal expressions ->
      let rec eval_elements values = function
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

and apply_one_with_builtins apply_builtin fn argument =
  match fn with
  | VClosure (parameter, body, environment) ->
      eval_with_builtins apply_builtin ((parameter, argument) :: environment) body
  | _ -> Error (Non_function_application fn)

let eval environment expression =
  eval_with_builtins
    (fun builtin args -> Error (Invalid_builtin_arguments (builtin, args)))
    environment expression

let apply_with_builtins apply_builtin fn arguments =
  List.fold_left (fun result argument ->
    match result with
    | Error _ as error -> error
    | Ok fn -> apply_one_with_builtins apply_builtin fn argument) (Ok fn) arguments
