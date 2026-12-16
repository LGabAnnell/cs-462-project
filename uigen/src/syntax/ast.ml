(** Abstract syntax for uigen programs. *)
exception Integer_out_of_range of string

type typ =
  | Int
  | Bool
  | String
  | UI
  | Unit
  | List of typ
  | Behaviour of typ
  | Event of typ
  | Arrow of typ * typ

type literal = Integer of int64 | Boolean of bool | String_literal of string | Unit_literal

type binop = Add | Subtract | Multiply | Equal | Less_than | Concat

type span = { start_pos : Lexing.position; end_pos : Lexing.position }
type 'a located = { value : 'a; span : span option }
let unlocated (value : 'a) = { value; span = None }

type expression = expression_node located
and expression_node =
  | Literal of literal
  | Identifier of string
  | Lambda of string located * typ located * expression
  | Builtin of Builtin.t * expression list
  | Apply of expression * expression
  | Let_in of string located * typ located option * expression * expression
  | If of expression * expression * expression
  | Binary of binop * expression * expression
  | List_literal of expression list

type declaration =
  | Let of string located * typ located option * expression
  | Event_declaration of string located * typ located

type program = { declarations : declaration list; render : expression }
