{
open Parser

exception Error of string

let keyword (word : string) = match word with
  | "let" -> LET | "event" -> EVENT | "render" -> RENDER | "in" -> IN
  | "if" -> IF | "then" -> THEN | "else" -> ELSE | "fn" -> FN
  | "Int" -> INT_TYPE | "Bool" -> BOOL_TYPE | "String" -> STRING_TYPE
  | "UI" -> UI_TYPE | "Unit" -> UNIT_TYPE | "List" -> LIST_TYPE
  | "Behaviour" -> BEHAVIOUR_TYPE | "Event" -> EVENT_TYPE
  | "true" -> TRUE | "false" -> FALSE
  | name ->
      match Builtin.of_name name with
      | None -> IDENTIFIER name
      | Some builtin ->
          match Builtin.arity builtin with
          | Builtin.One -> BUILTIN1 builtin
          | Builtin.Two -> BUILTIN2 builtin
          | Builtin.Three -> BUILTIN3 builtin
}

let digit = ['0'-'9']
let identifier = ['a'-'z' 'A'-'Z' '0'-'9']+
let whitespace = [' ' '\t' '\r']+

rule token = parse
  | whitespace { token lexbuf }
  | '\n' { Lexing.new_line lexbuf; token lexbuf }
  | digit+ as n {
      try
        let value = Int64.of_string n in
        if value = Int64.shift_left 1L 62 then MIN_MAG
        else if value > Int64.pred (Int64.shift_left 1L 62) then raise Exit
        else INTEGER value
      with Failure _ | Exit -> raise (Error ("Integer out of range: " ^ n))
    }
  | identifier as name { keyword name }
  | '"' {
      let start_pos = Lexing.lexeme_start_p lexbuf in
      let token = string_literal (Buffer.create 32) lexbuf in
      lexbuf.Lexing.lex_start_p <- start_pos;
      token
    }
  | "->" { ARROW } | "==" { EQUAL }
  | '(' { LPAREN } | ')' { RPAREN } | '[' { LBRACKET } | ']' { RBRACKET }
  | ':' { COLON } | ';' { SEMICOLON } | '=' { ASSIGN }
  | '+' { PLUS } | '-' { MINUS } | '*' { STAR } | '<' { LESS } | '^' { CARET }
  | eof { EOF }
  | _ as c { raise (Error (Printf.sprintf "Unexpected character: %C" c)) }

and string_literal buffer = parse
  | '"' { STRING (Buffer.contents buffer) }
  | "\\\"" { Buffer.add_char buffer '"'; string_literal buffer lexbuf }
  | "\\\\" { Buffer.add_char buffer '\\'; string_literal buffer lexbuf }
  | "\\n" { Buffer.add_char buffer '\n'; string_literal buffer lexbuf }
  | "\\t" { Buffer.add_char buffer '\t'; string_literal buffer lexbuf }
  | "\\r" { Buffer.add_char buffer '\r'; string_literal buffer lexbuf }
  | '\\' _ as escape { raise (Error ("Invalid string escape: " ^ escape)) }
  | '\\' eof { raise (Error "Unterminated string escape") }
  | '\n' { Lexing.new_line lexbuf; Buffer.add_char buffer '\n'; string_literal buffer lexbuf }
  | eof { raise (Error "Unterminated string literal") }
  | _ as c { Buffer.add_char buffer c; string_literal buffer lexbuf }
