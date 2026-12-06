open Uigen

let escape s =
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

let render ~pretty graph ui =
  let rec html level ui =
    let indent = if pretty then String.make (level * 2) ' ' else "" in
    match ui with
    | Eval.UIText s -> indent ^ "<span>" ^ escape s ^ "</span>"
    | Eval.UIButton (s,id) ->
        let name = match Construct.find_node graph id with
          | Some { kind = Construct.Source (name, _); _ } -> name
          | _ -> raise (Construct.Runtime_error "button source missing") in
        indent ^ "<button data-on=\"" ^ escape name ^ "\">" ^ escape s ^ "</button>"
    | Eval.UIDyn id ->
        (match Construct.find_node graph id with
         | Some { contents = Construct.Value (Eval.VUI ui); _ } -> html level ui
         | _ -> raise (Construct.Runtime_error "invalid dynamic UI"))
    | Eval.UIColumn items -> container level "column" items
    | Eval.UIRow items -> container level "row" items
  and container level kind items =
    let indent = if pretty then String.make (level * 2) ' ' else "" in
    let opening = indent ^ "<div class=\"" ^ kind ^ "\">" in
    match items with
    | [] -> opening ^ "</div>"
    | _ ->
        let separator = if pretty then "\n" else "" in
        opening ^ separator ^ String.concat separator (List.map (html (level + 1)) items) ^ separator ^ indent ^ "</div>"
  in html 0 ui
