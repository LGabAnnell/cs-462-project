type error_kind = Syntax_error | Lexical_error of string

type error = { kind : error_kind; span : Ast.span }

let error_at (lexbuf : Lexing.lexbuf) (kind : error_kind) =
  { kind; span = { Ast.start_pos = Lexing.lexeme_start_p lexbuf;
                   end_pos = Lexing.lexeme_end_p lexbuf } }

(* The grammar allows a let-expression as an application argument, so the
   parser can shift a following top-level let into the preceding expression.
   If parsing the whole program fails, try declaration boundaries at keyword
   tokens. Each part must independently parse as exactly one declaration, and
   the suffix must parse as a complete program. This preserves parses that the
   existing grammar already accepts. *)
exception Lexical_error_at of error

let parse_declarations (source : string) (text : string) =
  let lexbuf = Lexing.from_string text in
  Lexing.set_filename lexbuf source;
  let rec boundaries (result : Lexing.position list) =
    let token = Lexer.token lexbuf in
    let position = Lexing.lexeme_start_p lexbuf in
    match token with
    | Parser.EOF -> List.rev result
    | Parser.LET | Parser.EVENT | Parser.RENDER -> boundaries (position :: result)
    | _ -> boundaries result
  in
  let positions =
    try boundaries [] with Lexer.Error message ->
      raise (Lexical_error_at (error_at lexbuf (Lexical_error message)))
  in
  let parse_text (position : Lexing.position) (text : string) =
    let fragment = Lexing.from_string text in
    Lexing.set_filename fragment source;
    Lexing.set_position fragment position;
    try Some (Parser.program Lexer.token fragment)
    with Parsing.Parse_error | Lexer.Error _ | Ast.Integer_out_of_range _ -> None
  in
  let length = String.length text in
  let cache = Hashtbl.create 16 in
  let rec parse_from (position : Lexing.position) =
    let start = position.Lexing.pos_cnum in
    match Hashtbl.find_opt cache start with
    | Some result -> result
    | None ->
      let result = parse_uncached position in
      Hashtbl.add cache start result;
      result
  and parse_uncached (position : Lexing.position) =
    let start = position.Lexing.pos_cnum in
    let remainder = String.sub text start (length - start) in
    match parse_text position remainder with
    | Some program -> Some program
    | None -> try_boundaries position positions
  and try_boundaries (position : Lexing.position) (boundaries : Lexing.position list) = match boundaries with
    | [] -> None
    | boundary :: rest when boundary.Lexing.pos_cnum <= position.Lexing.pos_cnum ->
        try_boundaries position rest
    | boundary :: rest ->
        let start = position.Lexing.pos_cnum in
        let part = String.sub text start (boundary.Lexing.pos_cnum - start) in
        match parse_text position (part ^ "\nrender 0") with
        | Some { Ast.declarations = [declaration]; _ } ->
            (match parse_from boundary with
             | Some program ->
                 Some { program with Ast.declarations = declaration :: program.Ast.declarations }
             | None -> try_boundaries position rest)
        | _ -> try_boundaries position rest
  in
  parse_from { Lexing.pos_fname = source; pos_lnum = 1; pos_bol = 0; pos_cnum = 0 }

let program ~(filename : string) (text : string) =
  let lexbuf = Lexing.from_string text in
  Lexing.set_filename lexbuf filename;
  try Ok (Parser.program Lexer.token lexbuf) with
  | Lexer.Error message -> Error (error_at lexbuf (Lexical_error message))
  | Ast.Integer_out_of_range value ->
      Error (error_at lexbuf (Lexical_error ("Integer out of range: " ^ value)))
  | Parsing.Parse_error ->
      let original = error_at lexbuf Syntax_error in
      (try match parse_declarations filename text with
       | Some parsed -> Ok parsed
       | None -> Error original
       with Lexical_error_at error -> Error error)
