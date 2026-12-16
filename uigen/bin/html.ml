open Uigen

let escape (s : string) =
  let buffer = Buffer.create (String.length s) in
  String.iter (function
    | '&' -> Buffer.add_string buffer "&amp;"
    | '<' -> Buffer.add_string buffer "&lt;"
    | '>' -> Buffer.add_string buffer "&gt;"
    | '"' -> Buffer.add_string buffer "&quot;"
    | '\'' -> Buffer.add_string buffer "&#39;"
    | '\n' -> Buffer.add_string buffer "&#10;"
    | '\r' -> Buffer.add_string buffer "&#13;"
    | c -> Buffer.add_char buffer c) s;
  Buffer.contents buffer

let render ~(pretty : bool) (graph : Graph.t) (ui : Eval.ui) =
  let rec html (level : int) (ui : Eval.ui) =
    let indent = if pretty then String.make (level * 2) ' ' else "" in
    match ui with
    | Eval.UIText s -> indent ^ "<span>" ^ escape s ^ "</span>"
    | Eval.UIButton (s,id) ->
        let name = match Graph.find_node graph id with
          | Some { kind = Graph.Source (name, _); _ } -> name
          | _ -> raise (Reactive.Runtime_error "button source missing") in
        indent ^ "<button data-on=\"" ^ escape name ^ "\">" ^ escape s ^ "</button>"
    | Eval.UIDyn id ->
        (match Graph.find_node graph id with
         | Some { contents = Graph.Value (Eval.VUI ui); _ } -> html level ui
         | _ -> raise (Reactive.Runtime_error "invalid dynamic UI"))
    | Eval.UIColumn items -> container level "column" items
    | Eval.UIRow items -> container level "row" items
  and container (level : int) (kind : string) (items : Eval.ui list) =
    let indent = if pretty then String.make (level * 2) ' ' else "" in
    let opening = indent ^ "<div class=\"" ^ kind ^ "\">" in
    match items with
    | [] -> opening ^ "</div>"
    | _ ->
        let separator = if pretty then "\n" else "" in
        opening ^ separator ^ String.concat separator (List.map (html (level + 1)) items) ^ separator ^ indent ^ "</div>"
  in html 0 ui
