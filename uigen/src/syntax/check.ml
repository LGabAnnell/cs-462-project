open Ast

exception Error of string

let fail message = raise (Error message)
let expect actual expected = if actual <> expected then fail "type mismatch"

let rec plain = function
  | Int | Bool | String | UI | Unit -> true
  | List t -> plain t
  | Arrow (a, b) -> plain a && plain b
  | Behaviour _ | Event _ -> false

let valid_type = function
  | Behaviour t | Event t -> plain t
  | t -> plain t

let reactive = function
  | "map" | "map2" | "mapE" | "filterE" | "mergeWith" | "fold" | "hold" | "snapshot" -> true
  | _ -> false

let check ?(require_ui = true) program =
  try
    let all_events = List.fold_left (fun names -> function
      | Event_declaration (name, _) ->
          if List.mem name names then fail ("duplicate event: " ^ name);
          name :: names
      | Let _ -> names) [] program.declarations in
    let binder name = if List.mem name all_events then fail ("event name rebound: " ^ name) in
    let rec infer env events in_lambda expected expression =
      let infer' = infer env events in_lambda None in
      let check_as e t = expect (infer env events in_lambda (Some t) e) t in
      let result = match expression with
        | Literal (Integer _) -> Int | Literal (Boolean _) -> Bool
        | Literal (String_literal _) -> String | Literal Unit_literal -> Unit
        | Identifier name ->
            if List.mem name all_events && not (List.mem name events) then fail ("event used before declaration: " ^ name);
            (match List.assoc_opt name env with Some t -> t | None -> fail ("unbound variable: " ^ name))
        | Lambda (name, t, body) ->
            binder name;
            if not (plain t) then fail "function parameter must have a plain type";
            let body_t = infer ((name,t)::env) events true None body in
            if not (plain body_t) then fail "function result must have a plain type";
            Arrow (t, body_t)
        | Apply (f, x) ->
            (match infer' f with Arrow (a,b) -> check_as x a; b | _ -> fail "application of non-function")
        | Let_in (name, annotation, value, body) ->
            binder name;
            Option.iter (fun t -> if not (valid_type t) then fail "invalid annotation") annotation;
            let t = infer env events in_lambda annotation value in
            Option.iter (expect t) annotation;
            infer ((name,t)::env) events in_lambda expected body
        | If (condition, yes, no) ->
            check_as condition Bool;
            let t = infer env events in_lambda expected yes in
            check_as no t; t
        | Binary (op,a,b) ->
            (match op with
             | Add | Subtract | Multiply -> check_as a Int; check_as b Int; Int
             | Less_than -> check_as a Int; check_as b Int; Bool
             | Concat -> check_as a String; check_as b String; String
             | Equal -> let t = infer' a in
                 if not (List.mem t [Int; Bool; String]) then fail "invalid equality type";
                 check_as b t; Bool)
        | List_literal [] ->
            (match expected with Some (List UI) -> List UI | _ -> fail "empty list requires List UI context")
        | List_literal (x::xs) ->
            let element = match expected with Some (List t) -> Some t | _ -> None in
            let t = infer env events in_lambda element x in
            if not (plain t) then fail "list element must have a plain type";
            List.iter (fun e -> check_as e t) xs; List t
        | Builtin (name, args) ->
            if in_lambda && reactive name then fail (name ^ " cannot appear inside a function body");
            let arrow = function Arrow (a,b) when plain a && plain b -> a,b | _ -> fail "expected plain function" in
            let event = function Event a when plain a -> a | _ -> fail "expected event" in
            let behaviour = function Behaviour a when plain a -> a | _ -> fail "expected behaviour" in
            (match name, args with
            | "show", [x] -> check_as x Int; String
            | "text", [x] -> check_as x String; UI
            | ("column" | "row"), [x] -> check_as x (List UI); UI
            | "dyn", [x] -> check_as x (Behaviour UI); UI
            | "button", [label; Identifier name] ->
                check_as label String;
                if not (List.mem name events) then fail "button requires a declared event name";
                check_as (Identifier name) (Event Unit); UI
            | "button", _ -> fail "button requires a declared event name"
            | "map", [f;b] -> let a,c = arrow (infer' f) in check_as b (Behaviour a); Behaviour c
            | "map2", [f;x;y] -> let a,r = arrow (infer' f) in let b,c = arrow r in check_as x (Behaviour a); check_as y (Behaviour b); Behaviour c
            | "mapE", [f;e] -> let a,b = arrow (infer' f) in check_as e (Event a); Event b
            | "filterE", [f;e] -> let a,b = arrow (infer' f) in expect b Bool; check_as e (Event a); Event a
            | "mergeWith", [f;x;y] -> let a,r = arrow (infer' f) in let b,c = arrow r in expect a b; expect a c; check_as x (Event a); check_as y (Event a); Event a
            | "fold", [z;f;e] -> let a = event (infer' e) in let b,r = arrow (infer' f) in let f_a,result = arrow r in expect a f_a; expect b result; check_as z b; Behaviour b
            | "hold", [z;e] -> let a = event (infer' e) in check_as z a; Behaviour a
            | "snapshot", [f;e;b] -> let a = event (infer' e) in let x = behaviour (infer' b) in let f_a,r = arrow (infer' f) in let f_x,c = arrow r in expect a f_a; expect x f_x; Event c
            | _ -> fail "invalid built-in application")
      in
      Option.iter (expect result) expected; result
    in
    let rec declarations env events = function
      | [] -> let typ = infer env events false (if require_ui then Some UI else None) program.render in Ok typ
      | Event_declaration (name,t) :: rest ->
          if not (List.mem t [Int; Bool; String; Unit]) then fail "event payload must be scalar";
          declarations ((name,Event t)::env) (name::events) rest
      | Let (name, annotation, value) :: rest ->
          binder name;
          Option.iter (fun t -> if not (valid_type t) then fail "invalid annotation") annotation;
          let t = infer env events false annotation value in
          Option.iter (expect t) annotation;
          declarations ((name,t)::env) events rest
    in declarations [] [] program.declarations
  with Error message -> Error message
