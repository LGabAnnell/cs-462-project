(** Errors carry original-source byte positions, with an exclusive end. *)
type error_kind = Syntax_error | Lexical_error of string

type error = { kind : error_kind; span : Ast.span }

val program : filename:string -> string -> (Ast.program, error) result
