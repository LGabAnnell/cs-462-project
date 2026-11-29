open Uigen

let rec string_of_value = function
  | Eval.VInt n -> string_of_int n
  | Eval.VBool b -> string_of_bool b
  | Eval.VString s -> Printf.sprintf "%S" s
  | Eval.VUnit -> "()"
  | Eval.VClosure _ -> "<function>"
  | Eval.VUI ui -> string_of_ui ui
  | Eval.VNode id -> Printf.sprintf "<node %d>" id
  | Eval.VList values -> "[" ^ String.concat "; " (List.map string_of_value values) ^ "]"

and string_of_ui = function
  | Eval.UIText s -> Printf.sprintf "text %S" s
  | Eval.UIButton (s, id) -> Printf.sprintf "button %S <node %d>" s id
  | Eval.UIColumn uis -> "column [" ^ String.concat "; " (List.map string_of_ui uis) ^ "]"
  | Eval.UIRow uis -> "row [" ^ String.concat "; " (List.map string_of_ui uis) ^ "]"
  | Eval.UIDyn id -> Printf.sprintf "dyn <node %d>" id

let string_of_binop = function
  | Ast.Add -> "+" | Ast.Subtract -> "-" | Ast.Multiply -> "*"
  | Ast.Equal -> "==" | Ast.Less_than -> "<" | Ast.Concat -> "^"

let string_of_error = function
  | Eval.Unbound_variable name -> "unbound variable: " ^ name
  | Eval.Invalid_operands (op, left, right) ->
      Printf.sprintf "invalid operands for %s: %s and %s"
        (string_of_binop op) (string_of_value left) (string_of_value right)
  | Eval.Non_boolean_condition value ->
      "condition is not a boolean: " ^ string_of_value value
  | Eval.Non_function_application value ->
      "cannot apply non-function value: " ^ string_of_value value
  | Eval.Invalid_builtin_arguments (builtin, args) ->
      let name = match builtin with
        | Eval.Show -> "show" | Eval.Text -> "text" | Eval.Button -> "button"
        | Eval.Column -> "column" | Eval.Row -> "row" | Eval.Dyn -> "dyn"
        | _ -> "reactive built-in" in
      "invalid arguments to " ^ name ^ ": " ^ String.concat ", " (List.map string_of_value args)
  | Eval.Invalid_callback value ->
      "reactive callback is not callable: " ^ string_of_value value
  | Eval.Invalid_parent (_, value) ->
      "invalid reactive parent: " ^ string_of_value value

let evaluate program =
  let rec declarations environment = function
    | [] -> Eval.eval_with_builtins Construct.pure_builtin environment program.Ast.render |> Result.map_error string_of_error
    | Ast.Event_declaration (name, _) :: _ ->
        Error ("event declaration " ^ name ^ " is unsupported in eval mode")
    | Ast.Let (name, _, expression) :: rest ->
        (match Eval.eval_with_builtins Construct.pure_builtin environment expression with
         | Error error -> Error (string_of_error error)
         | Ok value -> declarations ((name, value) :: environment) rest)
  in
  declarations [] program.Ast.declarations

type mode = Auto | Eval | Construct

let rec string_of_type = function
  | Ast.Int -> "Int" | Ast.Bool -> "Bool" | Ast.String -> "String"
  | Ast.UI -> "UI" | Ast.Unit -> "Unit"
  | Ast.List t -> "List (" ^ string_of_type t ^ ")"
  | Ast.Behaviour t -> "Behaviour (" ^ string_of_type t ^ ")"
  | Ast.Event t -> "Event (" ^ string_of_type t ^ ")"
  | Ast.Arrow (a, b) -> "(" ^ string_of_type a ^ " -> " ^ string_of_type b ^ ")"

let kind_and_parents = function
  | Construct.Source (name, typ) -> "source " ^ name ^ " : " ^ string_of_type typ, []
  | Construct.Map (_, b) -> "map", [b]
  | Construct.Map2 (_, a, b) -> "map2", [a; b]
  | Construct.MapE (_, e) -> "mapE", [e]
  | Construct.FilterE (_, e) -> "filterE", [e]
  | Construct.MergeWith (_, a, b) -> "mergeWith", [a; b]
  | Construct.Fold (_, e) -> "fold", [e]
  | Construct.Hold e -> "hold", [e]
  | Construct.Snapshot (_, e, b) -> "snapshot", [e; b]

let string_of_ids ids =
  "[" ^ String.concat "; " (List.map string_of_int ids) ^ "]"

let print_construction (result : Construct.construction) =
  print_endline "Constructed graph (reactive nodes have not been evaluated):";
  List.iter (fun (node : Construct.node) ->
    let kind, parents = kind_and_parents node.kind in
    let contents = match node.contents with
      | Construct.Uninitialized -> "uninitialized"
      | Construct.No_occurrence -> "no occurrence"
      | Construct.Value value -> string_of_value value in
    Printf.printf "node %d: %s | parents: %s | contents: %s | dependents: %s | dirty: %s\n"
      node.id kind (string_of_ids parents) contents
      (string_of_ids (Construct.Node_set.elements node.dependents))
      (if Construct.Node_set.mem node.id result.dirty then "yes" else "no"))
    (Construct.nodes result.graph);
  Printf.printf "render: %s\n" (string_of_value result.value)

let construct ?(graph = true) program =
  match Construct.run program with
  | Ok result ->
      if graph then print_construction result
      else print_endline (string_of_value result.value);
      0
  | Error (Construct.Duplicate_source name) ->
      prerr_endline ("Construction error: duplicate event source: " ^ name); 1
  | Error (Construct.Evaluation_error error) ->
      prerr_endline ("Construction error: " ^ string_of_error error); 1

let location lexbuf =
  let position = Lexing.lexeme_start_p lexbuf in
  Printf.sprintf "%s:%d:%d" position.Lexing.pos_fname position.Lexing.pos_lnum
    (position.Lexing.pos_cnum - position.Lexing.pos_bol + 1)

(* The grammar allows a let-expression as an application argument, so the
   parser can shift a following top-level let into the preceding expression.
   If parsing the whole program fails, try declaration boundaries at keyword
   tokens. Each part must independently parse as exactly one declaration, and
   the suffix must parse as a complete program. This preserves parses that the
   existing grammar already accepts. *)
exception Lexical_error_at of string * string

let parse_declarations source text =
  let lexbuf = Lexing.from_string text in
  Lexing.set_filename lexbuf source;
  let rec boundaries result =
    let token = Lexer.token lexbuf in
    let offset = (Lexing.lexeme_start_p lexbuf).Lexing.pos_cnum in
    match token with
    | Parser.EOF -> List.rev result
    | Parser.LET | Parser.EVENT | Parser.RENDER -> boundaries (offset :: result)
    | _ -> boundaries result
  in
  let positions =
    try boundaries [] with Lexer.Error message ->
      raise (Lexical_error_at (location lexbuf, message))
  in
  let parse_text text =
    try Some (Parser.program Lexer.token (Lexing.from_string text))
    with Parsing.Parse_error | Lexer.Error _ | Ast.Integer_out_of_range _ -> None
  in
  let length = String.length text in
  let cache = Hashtbl.create 16 in
  let rec parse_from start =
    match Hashtbl.find_opt cache start with
    | Some result -> result
    | None ->
      let result = parse_uncached start in
      Hashtbl.add cache start result;
      result
  and parse_uncached start =
    let remainder = String.sub text start (length - start) in
    match parse_text remainder with
    | Some program -> Some program
    | None -> try_boundaries start positions
  and try_boundaries start = function
    | [] -> None
    | boundary :: rest when boundary <= start -> try_boundaries start rest
    | boundary :: rest ->
        let part = String.sub text start (boundary - start) in
        match parse_text (part ^ "\nrender 0") with
        | Some { Ast.declarations = [declaration]; _ } ->
            (match parse_from boundary with
             | Some program ->
                 Some { program with Ast.declarations = declaration :: program.Ast.declarations }
             | None -> try_boundaries start rest)
        | _ -> try_boundaries start rest
  in
  parse_from 0

let read_all channel =
  let buffer = Buffer.create 4096 in
  let bytes = Bytes.create 4096 in
  let rec read () =
    match input channel bytes 0 (Bytes.length bytes) with
    | 0 -> Buffer.contents buffer
    | count -> Buffer.add_subbytes buffer bytes 0 count; read ()
  in
  read ()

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

let event_line graph line =
  let lexbuf = Lexing.from_string line in
  let next () =
    let token = Lexer.token lexbuf in
    token, Lexing.lexeme_start lexbuf, Lexing.lexeme_end lexbuf in
  let error text = Error text in
  let rec items seen result (token, _, finish) =
    match token with
    | Parser.EOF -> Ok (List.rev result)
    | Parser.IDENTIFIER name ->
        if List.mem name seen then error ("duplicate event: " ^ name)
        else (match Construct.find_source graph name with
          | None -> error ("unknown event: " ^ name)
          | Some source ->
              let following = next () in
              let payload, after = match following with
                | Parser.ASSIGN, eq_start, eq_end when eq_start = finish ->
                    let tok, lit_start, lit_end = next () in
                    if lit_start <> eq_end && not (match tok with Parser.STRING _ -> eq_end < String.length line && line.[eq_end] = '"' | _ -> false) then raise (Failure "missing payload");
                    (match tok with
                     | Parser.INTEGER n -> Eval.VInt n, next ()
                     | Parser.MINUS ->
                         let tok, neg_start, _ = next () in
                         if neg_start <> lit_end then raise (Failure "malformed integer");
                         (match tok with
                          | Parser.INTEGER n -> Eval.VInt (-n), next ()
                          | Parser.MIN_MAG -> Eval.VInt min_int, next ()
                          | _ -> raise (Failure "malformed integer"))
                     | Parser.MIN_MAG -> raise (Failure "Integer out of range: 4611686018427387904")
                     | Parser.TRUE -> Eval.VBool true, next ()
                     | Parser.FALSE -> Eval.VBool false, next ()
                     | Parser.STRING s -> Eval.VString s, next ()
                     | Parser.LPAREN ->
                         let tok, pos, _ = next () in
                         if tok <> Parser.RPAREN || pos <> lit_end then raise (Failure "malformed Unit payload");
                         Eval.VUnit, next ()
                     | _ -> raise (Failure "malformed payload"))
                | _ when source.payload_type = Ast.Unit -> Eval.VUnit, following
                | _ -> raise (Failure "missing payload") in
              let typ = match payload with
                | Eval.VInt _ -> Ast.Int | Eval.VBool _ -> Ast.Bool
                | Eval.VString _ -> Ast.String | Eval.VUnit -> Ast.Unit
                | _ -> assert false in
              if typ <> source.payload_type then error ("wrong payload type: " ^ name)
              else let _, after_start, _ = after in
                if after_start < String.length line && after_start > 0 &&
                   not (List.mem line.[after_start - 1] [' '; '\t'; '\r'; '\n']) then
                  error "event items must be separated by spaces"
                else items (name::seen) ((source.id,payload)::result) after)
    | _ -> error "malformed event item"
  in
  try items [] [] (next ()) with Lexer.Error message | Failure message -> Error message

let run_frames source_has_file construction =
  let graph = ref (Construct.initialize construction) in
  let ui = match construction.Construct.value with
    | Eval.VUI ui -> ui | _ -> raise (Construct.Runtime_error "render is not UI") in
  List.iter (fun (source : Construct.source) ->
    match source.payload_type with
    | Ast.Unit -> Printf.eprintf "%s\n%!" source.name
    | typ -> Printf.eprintf "%s=<%s>\n%!" source.name (string_of_type typ))
    (Construct.sources !graph);
  let previous = ref (render ~pretty:false !graph ui) in
  let tick = ref 0 in
  let print () = Printf.printf "<!-- tick %d -->\n%s\n%!" !tick (render ~pretty:true !graph ui) in
  print ();
  if source_has_file then
    (try while true do
      let line = input_line stdin in
      match event_line !graph line with
      | Error message -> prerr_endline ("Event error: " ^ message)
      | Ok occurrences ->
          incr tick;
          graph := Construct.tick !graph occurrences;
          let frame = render ~pretty:false !graph ui in
          if frame <> !previous then (print (); previous := frame)
    done with End_of_file -> ());
  0

let run mode ~source_has_file source channel =
  let text = read_all channel in
  let lexbuf = Lexing.from_string text in
  Lexing.set_filename lexbuf source;
  try
    let program =
      try Parser.program Lexer.token lexbuf
      with Parsing.Parse_error ->
        match parse_declarations source text with
        | Some program -> program
        | None -> raise Parsing.Parse_error
    in
    (match Check.check ~require_ui:(mode = Auto) program with
     | Error message -> prerr_endline ("Type or syntax error: " ^ message); 1
     | Ok _ ->
       match mode with
       | Construct -> construct program
       | Eval ->
           (match evaluate program with
            | Ok value -> print_endline (string_of_value value); 0
            | Error message -> prerr_endline ("Evaluation error: " ^ message); 1)
       | Auto ->
           (match Construct.run program with
            | Ok construction -> run_frames source_has_file construction
            | Error (Construct.Duplicate_source name) -> prerr_endline ("duplicate event: " ^ name); 1
            | Error (Construct.Evaluation_error error) -> prerr_endline ("Construction error: " ^ string_of_error error); 1))
  with
  | Ast.Integer_out_of_range value ->
      Printf.eprintf "%s: lexical error: Integer out of range: %s\n" (location lexbuf) value; 1
  | Lexer.Error message ->
      Printf.eprintf "%s: lexical error: %s\n" (location lexbuf) message; 1
  | Lexical_error_at (where, message) ->
      Printf.eprintf "%s: lexical error: %s\n" where message; 1
  | Construct.Runtime_error message -> prerr_endline ("Internal error: " ^ message); 1
  | Parsing.Parse_error ->
      Printf.eprintf "%s: syntax error\n" (location lexbuf); 1

let main () =
  let usage () = prerr_endline "Usage: uigen [--mode auto|eval|construct] [FILE]"; 1 in
  let rec arguments mode path = function
    | [] -> Some (mode, path)
    | "--" :: rest ->
        (match path, rest with
         | _, [] -> Some (mode, path)
         | None, [file] -> Some (mode, Some file)
         | _ -> None)
    | "--mode" :: value :: rest ->
        (match mode, value with
         | None, "auto" -> arguments (Some Auto) path rest
         | None, "eval" -> arguments (Some Eval) path rest
         | None, "construct" -> arguments (Some Construct) path rest
         | _ -> None)
    | "--mode" :: [] -> None
    | arg :: _ when String.length arg > 0 && arg.[0] = '-' -> None
    | arg :: rest ->
        (match path with None -> arguments mode (Some arg) rest | Some _ -> None)
  in
  match arguments None None (List.tl (Array.to_list Sys.argv)) with
  | None -> usage ()
  | Some (mode, path) ->
    let mode = Option.value mode ~default:Auto in
    match path with
    | None -> run mode ~source_has_file:false "<stdin>" stdin
    | Some path ->
      (try
         let channel = open_in path in
         Fun.protect ~finally:(fun () -> close_in_noerr channel)
           (fun () -> run mode ~source_has_file:true path channel)
       with Sys_error message -> prerr_endline message; 1)

let () =
  let status = try main () with Sys_error message -> prerr_endline message; 1 in
  exit status
