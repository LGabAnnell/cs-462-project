open Ast

type diagnostic_kind =
  | Type_mismatch | Unbound_variable | Event_before_declaration
  | Duplicate_event | Event_rebound | Invalid_type | Invalid_application
  | Invalid_equality | Empty_list | Invalid_builtin | Reactive_in_function

type related = { span : span; label : string }

type diagnostic = {
  kind : diagnostic_kind;
  label : string;
  expected : typ option;
  actual : typ option;
  span : span option;
  message : string;
  hint : string option;
  related : related list;
}

type expectation = Unconstrained | Expected of typ * related list | Unavailable

let rec string_of_type (typ : typ) = match typ with
  | Int -> "Int" | Bool -> "Bool" | String -> "String" | UI -> "UI" | Unit -> "Unit"
  | List t -> "List (" ^ string_of_type t ^ ")"
  | Behaviour t -> "Behaviour (" ^ string_of_type t ^ ")"
  | Event t -> "Event (" ^ string_of_type t ^ ")"
  | Arrow (a, b) -> "(" ^ string_of_type a ^ " -> " ^ string_of_type b ^ ")"

let rec plain (typ : typ) = match typ with
  | Int | Bool | String | UI | Unit -> true
  | List t -> plain t
  | Arrow (a, b) -> plain a && plain b
  | Behaviour _ | Event _ -> false

let valid_type (typ : typ) = match typ with
  | Behaviour t | Event t -> plain t
  | t -> plain t

let check_all ?(require_ui : bool = true) (program : Ast.program) =
  let diagnostics = ref [] in
  let count = ref 0 in
  let report ?(hint : string option) ?(related : related list = [])
      ~(kind : diagnostic_kind) ?(expected : typ option) ?(actual : typ option)
      ~(label : string) (span : span option) (message : string) =
    incr count;
    diagnostics := { kind; label; expected; actual; span; message; hint; related } :: !diagnostics
  in
  let first_events = Hashtbl.create 16 in
  List.iter (function
    | Event_declaration (name, _) ->
        if not (Hashtbl.mem first_events name.value) then Hashtbl.add first_events name.value name.span
    | Let _ -> ()) program.declarations;
  let event_reference (name : string) =
    match Hashtbl.find_opt first_events name with
    | Some (Some span) -> [{ span; label = "Event declared here" }]
    | _ -> []
  in
  let binder (name : string located) =
    if Hashtbl.mem first_events name.value then (
      report ~label:"Event name rebound" ~kind:Event_rebound ~related:(event_reference name.value) name.span ("event name rebound: " ^ name.value ^ ". Event names cannot be used for other bindings");
      false
    ) else true
  in
  let annotation_valid (annotation : typ located option) =
    match annotation with
    | Some t when not (valid_type t.value) ->
        report ~kind:Invalid_type ~label:"Invalid annotation" ~actual:t.value t.span ("Invalid annotation " ^ string_of_type t.value ^ ". Reactive types must contain plain types and cannot be nested inside other types");
        false
    | _ -> true
  in
  let rec infer (env : (string * typ option) list) (events : string list)
    (in_lambda : bool)
    (expected : expectation)
    (context : string)
    (expression : expression) =
    let before = !count in
    let infer_free (e : expression) = infer env events in_lambda Unconstrained "Expression" e in
    let infer_as ?(related : related list = []) (e : expression) (t : typ)
      (label : string) = infer env events in_lambda (Expected (t, related)) label e in
    let infer_unknown (e : expression) = infer env events in_lambda Unavailable "Expression" e in
    let mismatch ?(related : related list = []) (span : span option) (label : string) (expected : typ) (actual : typ) =
      if expected <> actual then
        let hint =
          if label = "Argument 1 of text" && actual = Int then
            Some "Use show to convert an Int to a String."
          else None in
        report ?hint ~related ~kind:Type_mismatch ~expected ~actual ~label span (Printf.sprintf "%s expects %s, but this expression has type %s" label (string_of_type expected) (string_of_type actual))
    in
    let check_pair (span : span option) (label : string) (expected : typ option) (actual : typ option) =
      match expected, actual with
      | Some expected, Some actual -> mismatch span label expected actual
      | _ -> ()
    in
    let function_type (label : string) (e : expression) (t : typ option) =
      match t with
      | Some (Arrow (a, b)) when plain a && plain b -> Some (a, b)
      | Some t -> report ~kind:Invalid_application ~label:"Expected a plain function" ~actual:t e.span (Printf.sprintf "%s expects a plain function, but this expression has type %s" label (string_of_type t)); None
      | None -> None
    in
    let second_parameter (name : string) (e : expression) (t : typ) =
      match t with
      | Arrow (a, b) when plain a && plain b -> Some (a, b)
      | t ->
          report ~kind:Invalid_application ~label:"Expected another function parameter" ~actual:t e.span (Printf.sprintf "%s callback must take a second parameter, but returns %s after its first parameter" name (string_of_type t));
          None
    in
    let event_type (label : string) (e : expression) (t : typ option) =
      match t with
      | Some (Event a) when plain a -> Some a
      | Some t -> report ~kind:Invalid_type ~label:"Expected an Event" ~actual:t e.span (Printf.sprintf "%s expects an Event, but this expression has type %s" label (string_of_type t)); None
      | None -> None
    in
    let behaviour_type (label : string) (e : expression) (t : typ option) =
      match t with
      | Some (Behaviour a) when plain a -> Some a
      | Some t -> report ~kind:Invalid_type ~label:"Expected a Behaviour" ~actual:t e.span (Printf.sprintf "%s expects a Behaviour, but this expression has type %s" label (string_of_type t)); None
      | None -> None
    in
    let argument ?(related : related list = []) (e : expression) (expected : typ option) (label : string) =
      match expected with
      | Some t -> infer_as ~related e t label
      | None -> infer_unknown e
    in
    let parent_argument (e : expression) (payload : typ option) (kind : [> `Behaviour ]) (label : string) =
      match payload with
      | Some t ->
          let expected = if kind = `Behaviour then Behaviour t else Event t in
          ignore (infer_as e expected label); None
      | None ->
          let actual = infer_unknown e in
          if kind = `Behaviour then behaviour_type label e actual
          else event_type label e actual
    in
    let arg (name : string) (n : int) = Printf.sprintf "Argument %d of %s" n name in
    let result = match expression.value with
      | Literal (Integer _) -> Some Int
      | Literal (Boolean _) -> Some Bool
      | Literal (String_literal _) -> Some String
      | Literal Unit_literal -> Some Unit
      | Identifier name ->
          (match List.assoc_opt name env with
           | Some t -> t
           | None when Hashtbl.mem first_events name && not (List.mem name events) ->
               report ~label:"Used before declaration" ~kind:Event_before_declaration ~related:(event_reference name) expression.span ("event used before declaration: " ^ name ^ ". Declare this event before using it"); None
           | None -> report ~label:"Unknown name" ~kind:Unbound_variable expression.span ("unbound variable: " ^ name ^ ". Declare it before use"); None)
      | Lambda (name, annotation, body) ->
          let binding_ok = binder name in
          let type_ok = plain annotation.value in
          if not type_ok then report ~kind:Invalid_type ~label:"Invalid parameter type" ~actual:annotation.value annotation.span ("Function parameter " ^ name.value ^ " must have a plain type, but has " ^ string_of_type annotation.value);
          let env = (name.value, if binding_ok && type_ok then Some annotation.value else None) :: env in
          let body_t = infer env events true Unconstrained "Function body" body in
          (match body_t with
           | Some t when not (plain t) -> report ~kind:Invalid_type ~label:"Invalid function result" ~actual:t body.span ("Function result must have a plain type, but has " ^ string_of_type t); None
           | Some t when type_ok -> Some (Arrow (annotation.value, t))
           | _ -> None)
      | Apply (f, x) ->
          let ft = infer_free f in
          (match ft with
           | Some (Arrow (a, b)) -> ignore (infer_as x a "Function argument"); Some b
           | Some t -> report ~label:"Expected a function" ~kind:Invalid_application ~actual:t f.span ("Cannot apply an expression of type " ^ string_of_type t ^ ". A function is required"); ignore (infer_unknown x); None
           | None -> ignore (infer_unknown x); None)
      | Let_in (name, annotation, value, body) ->
          let binding_ok = binder name in
          let annotation_ok = annotation_valid annotation in
          let expectation = match annotation with
            | Some t when annotation_ok -> Expected (t.value, (match t.span with Some span -> [{ span; label = "Annotation here" }] | None -> []))
            | Some _ -> Unavailable
            | None -> Unconstrained in
          let value_t = infer env events in_lambda expectation ("Binding " ^ name.value) value in
          let env = (name.value, if binding_ok && annotation_ok then value_t else None) :: env in
          infer env events in_lambda expected context body
      | If (condition, yes, no) ->
          ignore (infer_as condition Bool "If condition");
          let yes_t = infer env events in_lambda expected "Then branch" yes in
          let no_expected = match yes_t, expected with
            | Some t, _ -> Some t
            | None, Expected (t, _) -> Some t
            | None, _ -> None in
          let related = match expected with Expected (_, related) -> related | _ -> [] in
          ignore (argument ~related no no_expected "Else branch"); yes_t
      | Binary (op, left, right) ->
          (match op with
           | Add | Subtract | Multiply | Less_than | Concat ->
               let symbol, operand, result = match op with
                 | Add -> "+", Int, Int | Subtract -> "-", Int, Int
                 | Multiply -> "*", Int, Int | Less_than -> "<", Int, Bool
                 | _ -> "^", String, String in
               ignore (infer_as left operand ("Left operand of " ^ symbol));
               ignore (infer_as right operand ("Right operand of " ^ symbol)); Some result
           | Equal ->
               let comparable (t : typ option) = match t with
                 | Some (Int | Bool | String as t) -> Some t
                 | _ -> None in
               let left_t = infer_free left in
               let left_comparable = comparable left_t in
               (match left_t, left_comparable with Some t, None ->
                  report ~label:"Unsupported equality operand" ~kind:Invalid_equality ~actual:t left.span ("Equality supports Int, Bool, or String, but the left operand has type " ^ string_of_type t)
                | _ -> ());
               let right_t = match left_comparable with
                 | Some _ -> infer_free right
                 | None -> infer_unknown right in
               let right_comparable = comparable right_t in
               (match right_t, right_comparable with Some t, None ->
                  report ~label:"Unsupported equality operand" ~kind:Invalid_equality ~actual:t right.span ("Equality supports Int, Bool, or String, but the right operand has type " ^ string_of_type t)
                | _ -> ());
               (match left_comparable, right_comparable with
                | Some l, Some r ->
                    mismatch right.span "Right operand of ==" l r
                | _ -> ()); Some Bool)
      | List_literal [] ->
          (match expected with
           | Expected (List UI, _) -> Some (List UI)
           | Unavailable -> None
           | _ -> report ~label:"Element type cannot be inferred" ~kind:Empty_list expression.span "An empty list requires a List UI context"; None)
      | List_literal (first :: rest) ->
          let element_expected = match expected with
            | Expected (List t, related) -> Expected (t, related)
            | Unavailable -> Unavailable
            | _ -> Unconstrained in
          let first_t = infer env events in_lambda element_expected "List item 1" first in
          (match first_t with
           | Some t when not (plain t) -> report ~kind:Invalid_type ~label:"Invalid list element" ~actual:t first.span ("List elements must have a plain type, but this item has type " ^ string_of_type t)
           | _ -> ());
          let remaining_expected = match first_t, element_expected with
            | Some t, _ when plain t -> Some t
            | _, Expected (t, _) -> Some t
            | _ -> None in
          ignore (List.fold_left (fun (expected, i) e ->
            let related = match element_expected with Expected (_, related) -> related | _ -> [] in
            let actual = argument ~related e expected (Printf.sprintf "List item %d" i) in
            (match actual with
             | Some t when not (plain t) -> report ~kind:Invalid_type ~label:"Invalid list element" ~actual:t e.span ("List elements must have a plain type, but this item has type " ^ string_of_type t)
             | _ -> ());
            let expected = match expected, actual with
              | None, Some t when plain t -> Some t
              | _ -> expected in
            expected, i + 1) (remaining_expected, 2) rest);
          Option.map (fun t -> List t) first_t
      | Builtin (builtin, args) ->
          let name = Builtin.name builtin in
          if in_lambda && Builtin.is_reactive builtin then report ~label:"Reactive expression in function" ~kind:Reactive_in_function expression.span (name ^ " cannot appear inside a function body. Create reactive values outside functions");
          let invalid () =
            report ~label:"Invalid built-in application" ~kind:Invalid_builtin expression.span ("Invalid application of built-in " ^ name ^ ". Check its name and number of arguments");
            List.iter (fun e -> ignore (infer_unknown e)) args; None
          in
          let unary (f : expression -> 'a option) = match args with [a] -> f a | _ -> invalid () in
          let binary (f : expression -> expression -> 'a option) = match args with [a; b] -> f a b | _ -> invalid () in
          let ternary (f : expression -> expression -> expression -> 'a option) =
            match args with [a; b; c] -> f a b c | _ -> invalid () in
          (match builtin with
          | Builtin.Show -> unary (fun x -> ignore (infer_as x Int (arg name 1)); Some String)
          | Builtin.Text -> unary (fun x -> ignore (infer_as x String (arg name 1)); Some UI)
          | (Builtin.Column | Builtin.Row) -> unary (fun x -> ignore (infer_as x (List UI) (arg name 1)); Some UI)
          | Builtin.Dyn -> unary (fun x -> ignore (infer_as x (Behaviour UI) (arg name 1)); Some UI)
          | Builtin.Button -> binary (fun label event ->
               ignore (infer_as label String (arg name 1));
               (match event.value with
                | Identifier n when List.mem n events -> ignore (infer_as event (Event Unit) (arg name 2))
                | Identifier n when Hashtbl.mem first_events n -> ignore (infer_free event)
                | _ -> report ~kind:Invalid_builtin ~label:"Expected a declared Unit event" event.span "Argument 2 of button must be the name of a declared Unit event";
                    (match event.value with Identifier _ -> () | _ -> ignore (infer_unknown event)));
               Some UI)
          | (Builtin.Map | Builtin.MapE | Builtin.FilterE) -> binary (fun f parent ->
               let ft = infer_free f in
               let parts = function_type (arg name 1) f ft in
               let a = Option.map fst parts in
               let b = Option.map snd parts in
               if builtin = Builtin.FilterE then check_pair f.span "filterE callback result" (Some Bool) b;
               ignore (parent_argument parent a (if builtin = Builtin.Map then `Behaviour else `Event) (arg name 2));
               (match builtin, a, b with
                | Builtin.Map, _, Some b -> Some (Behaviour b)
                | Builtin.MapE, _, Some b -> Some (Event b)
                | Builtin.FilterE, Some a, _ -> Some (Event a)
                | _ -> None))
          | (Builtin.Map2 | Builtin.MergeWith) -> ternary (fun f left right ->
               let ft = infer_free f in
               let first = function_type (arg name 1) f ft in
               let second = match first with
                 | Some (_, t) -> second_parameter name f t
                 | None -> None in
               let a = Option.map fst first in
               let b = Option.map fst second in
               let c = Option.map snd second in
               if builtin = Builtin.MergeWith then (
                 check_pair f.span "mergeWith callback second parameter" a b;
                 check_pair f.span "mergeWith callback result" a c
               );
               let kind = if builtin = Builtin.Map2 then `Behaviour else `Event in
               let left_payload = parent_argument left a kind (arg name 2) in
               let right_payload = parent_argument right (if builtin = Builtin.MergeWith then a else b) kind (arg name 3) in
               if builtin = Builtin.MergeWith && a = None then
                 check_pair right.span (arg name 3 ^ " payload") left_payload right_payload;
               (match builtin, a, c with
                | Builtin.Map2, _, Some c -> Some (Behaviour c)
                | Builtin.MergeWith, Some a, _ -> Some (Event a)
                | _ -> None))
          | Builtin.Hold -> binary (fun initial event ->
               let event_t = infer_free event in
               let payload = event_type (arg name 2) event event_t in
               ignore (argument initial payload (arg name 1));
               Option.map (fun t -> Behaviour t) payload)
          | Builtin.Fold -> ternary (fun initial f event ->
               let event_t = infer_free event in
               let payload = event_type (arg name 3) event event_t in
               let ft = infer_free f in
               let first = function_type (arg name 2) f ft in
               let second = match first with
                 | Some (_, t) -> second_parameter name f t
                 | None -> None in
               let accumulator = Option.map fst first in
               check_pair f.span "fold callback event parameter" payload (Option.map fst second);
               check_pair f.span "fold callback result" accumulator (Option.map snd second);
               ignore (argument initial accumulator (arg name 1));
               Option.map (fun t -> Behaviour t) accumulator)
          | Builtin.Snapshot -> ternary (fun f event behaviour ->
               let event_t = infer_free event in
               let payload = event_type (arg name 2) event event_t in
               let behaviour_t = infer_free behaviour in
               let current = behaviour_type (arg name 3) behaviour behaviour_t in
               let ft = infer_free f in
               let first = function_type (arg name 1) f ft in
               let second = match first with
                 | Some (_, t) -> second_parameter name f t
                 | None -> None in
               check_pair f.span "snapshot callback event parameter" payload (Option.map fst first);
               check_pair f.span "snapshot callback behaviour parameter" current (Option.map fst second);
               Option.map (fun (_, t) -> Event t) second))
    in
    (match expected, result with
     | Expected (t, related), Some actual when !count = before && t <> actual -> mismatch ~related expression.span context t actual
     | _ -> ());
    if !count = before then result else None
  in
  let rec declarations (env : (string * typ option) list) (events : string list) (items : declaration list) =
    match items with
    | [] -> infer env events false (if require_ui then Expected (UI, []) else Unconstrained) "Render expression" program.render
    | Event_declaration (name, payload) :: rest ->
        let first_span = Hashtbl.find first_events name.value in
        let valid = List.mem payload.value [Int; Bool; String; Unit] in
        let duplicate = List.mem name.value events in
        if duplicate then (
          let related = match first_span with Some span -> [{ span; label = "First declaration is here" }] | None -> [] in
          report ~label:"Duplicate event" ~kind:Duplicate_event ~related name.span ("duplicate event: " ^ name.value)
        );
        if not valid then report ~kind:Invalid_type ~label:"Invalid event payload" ~actual:payload.value payload.span ("Event " ^ name.value ^ " must have an Int, Bool, String, or Unit payload, but has " ^ string_of_type payload.value);
        if duplicate then
          declarations env events rest
        else
          declarations ((name.value, if valid then Some (Event payload.value) else None) :: env) (name.value :: events) rest
    | Let (name, annotation, value) :: rest ->
        let binding_ok = binder name in
        let annotation_ok = annotation_valid annotation in
        let expected = match annotation with
          | Some t when annotation_ok -> Expected (t.value, (match t.span with Some span -> [{ span; label = "Annotation here" }] | None -> []))
          | Some _ -> Unavailable
          | None -> Unconstrained in
        let value_t = infer env events false expected ("Binding " ^ name.value) value in
        let env = (name.value, if binding_ok && annotation_ok then value_t else None) :: env in
        declarations env events rest
  in
  let typ = declarations [] [] program.declarations in
  let order (d : diagnostic) = match d.span with Some s -> s.start_pos.Lexing.pos_cnum | None -> max_int in
  let errors = List.stable_sort (fun a b -> compare (order a) (order b)) (List.rev !diagnostics) in
  match errors, typ with
  | [], Some typ -> Ok typ
  | [], None -> Error [{ kind = Invalid_type; label = "Type could not be determined"; expected = None; actual = None; span = program.render.span; message = "Could not determine the render type"; hint = None; related = [] }]
  | errors, _ -> Error errors

let check ?(require_ui : bool = true) (program : Ast.program) =
  match check_all ~require_ui program with
  | Ok typ -> Ok typ
  | Error (error :: _) -> Error error.message
  | Error [] -> assert false
