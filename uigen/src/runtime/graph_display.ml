let rec string_of_value (value : Eval.value) = match value with
  | Eval.VInt n -> Int64.to_string n
  | Eval.VBool b -> string_of_bool b
  | Eval.VString s -> Printf.sprintf "%S" s
  | Eval.VUnit -> "()"
  | Eval.VClosure _ -> "<function>"
  | Eval.VUI ui -> string_of_ui ui
  | Eval.VNode id -> Printf.sprintf "<node %d>" id
  | Eval.VList values -> "[" ^ String.concat "; " (List.map string_of_value values) ^ "]"

and string_of_ui (ui : Eval.ui) = match ui with
  | Eval.UIText s -> Printf.sprintf "text %S" s
  | Eval.UIButton (s, id) -> Printf.sprintf "button %S <node %d>" s id
  | Eval.UIColumn uis -> "column [" ^ String.concat "; " (List.map string_of_ui uis) ^ "]"
  | Eval.UIRow uis -> "row [" ^ String.concat "; " (List.map string_of_ui uis) ^ "]"
  | Eval.UIDyn id -> Printf.sprintf "dyn <node %d>" id

let rec string_of_type (typ : Ast.typ) = match typ with
  | Ast.Int -> "Int" | Ast.Bool -> "Bool" | Ast.String -> "String"
  | Ast.UI -> "UI" | Ast.Unit -> "Unit"
  | Ast.List t -> "List (" ^ string_of_type t ^ ")"
  | Ast.Behaviour t -> "Behaviour (" ^ string_of_type t ^ ")"
  | Ast.Event t -> "Event (" ^ string_of_type t ^ ")"
  | Ast.Arrow (a, b) -> "(" ^ string_of_type a ^ " -> " ^ string_of_type b ^ ")"

let kind_and_parents (kind : Graph.node_kind) =
  let label = match kind with
    | Graph.Source (name, typ) -> "source " ^ name ^ " : " ^ string_of_type typ
    | Graph.Map _ -> Builtin.name Builtin.Map
    | Graph.Map2 _ -> Builtin.name Builtin.Map2
    | Graph.MapE _ -> Builtin.name Builtin.MapE
    | Graph.FilterE _ -> Builtin.name Builtin.FilterE
    | Graph.MergeWith _ -> Builtin.name Builtin.MergeWith
    | Graph.Fold _ -> Builtin.name Builtin.Fold
    | Graph.Hold _ -> Builtin.name Builtin.Hold
    | Graph.Snapshot _ -> Builtin.name Builtin.Snapshot in
  label, Graph.parents kind
