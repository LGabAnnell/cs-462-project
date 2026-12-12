open Uigen
open Ast
open Eval

let parse source =
  match Parse.program ~filename:"" source with
  | Ok program -> program
  | Error _ -> failwith ("parse: " ^ source)

let int n = unlocated (Literal (Integer (Int64.of_int n)))
let bool b = unlocated (Literal (Boolean b))
let str s = unlocated (Literal (String_literal s))
let unit = unlocated (Literal Unit_literal)
let id name = unlocated (Identifier name)
let bin op x y = unlocated (Binary (op, x, y))
let lambda name body = unlocated (Lambda (unlocated name, unlocated Int, body))
let apply fn arg = unlocated (Apply (fn, arg))
let let_in name value body = unlocated (Let_in (unlocated name, None, value, body))

let check name env expression expected =
  if eval env expression <> expected then failwith ("Failed: " ^ name)

let () =
  List.iter (fun (name, expression, expected) -> check name [] expression (Ok expected))
    [ "integer", int 42, VInt 42L;
      "true", bool true, VBool true;
      "false", bool false, VBool false;
      "string", str "hello", VString "hello";
      "unit", unit, VUnit;
      "add", bin Add (int 2) (int 3), VInt 5L;
      "subtract", bin Subtract (int 2) (int 3), VInt (-1L);
      "multiply", bin Multiply (int 2) (int 3), VInt 6L;
      "less true", bin Less_than (int 2) (int 3), VBool true;
      "less false", bin Less_than (int 3) (int 2), VBool false;
      "concat", bin Concat (str "a") (str "b"), VString "ab";
      "int equal", bin Equal (int 3) (int 3), VBool true;
      "int unequal", bin Equal (int 3) (int 2), VBool false;
      "bool equal", bin Equal (bool true) (bool true), VBool true;
      "bool unequal", bin Equal (bool true) (bool false), VBool false;
      "string equal", bin Equal (str "a") (str "a"), VBool true;
      "string unequal", bin Equal (str "a") (str "b"), VBool false ];
  check "invalid add" [] (bin Add (int 1) (bool true))
    (Error (Invalid_operands (Add, VInt 1L, VBool true)));
  check "invalid equality" [] (bin Equal unit unit)
    (Error (Invalid_operands (Equal, VUnit, VUnit)));
  check "mixed equality" [] (bin Equal (int 1) (bool true))
    (Error (Invalid_operands (Equal, VInt 1L, VBool true)));
  check "lookup first" ["x", VInt 2L; "x", VInt 3L] (id "x") (Ok (VInt 2L));
  check "unbound" [] (id "missing") (Error (Unbound_variable "missing"));
  check "shadowing" ["x", VInt 3L] (unlocated (Let_in (unlocated "x", None, int 9, id "x"))) (Ok (VInt 9L));
  check "initializer scope" ["x", VInt 3L]
    (unlocated (Let_in (unlocated "x", Option.map unlocated (Some Bool), bin Add (id "x") (int 1), id "x"))) (Ok (VInt 4L));
  check "nonrecursive initializer" [] (unlocated (Let_in (unlocated "x", None, id "x", int 1)))
    (Error (Unbound_variable "x"));
  check "true branch only" [] (unlocated (If (bool true, int 1, id "missing"))) (Ok (VInt 1L));
  check "false branch only" [] (unlocated (If (bool false, id "missing", int 2))) (Ok (VInt 2L));
  check "nonboolean condition" [] (unlocated (If (int 1, int 2, int 3)))
    (Error (Non_boolean_condition (VInt 1L)));
  check "condition error" [] (unlocated (If (id "missing", int 2, int 3)))
    (Error (Unbound_variable "missing"));
  check "left error first" [] (bin Add (id "left") (id "right"))
    (Error (Unbound_variable "left"));
  check "right error" [] (bin Add (int 1) (id "right"))
    (Error (Unbound_variable "right"));
  check "closure captures environment" ["x", VInt 3L] (lambda "y" (id "x"))
    (Ok (VClosure ("y", id "x", ["x", VInt 3L])));
  check "lexical scope" []
    (let_in "x" (int 3)
       (let_in "f" (lambda "y" (bin Add (id "x") (id "y")))
          (let_in "x" (int 100) (apply (id "f") (int 4)))))
    (Ok (VInt 7L));
  check "parameter shadows captured binding" ["x", VInt 3L]
    (apply (lambda "x" (id "x")) (int 9)) (Ok (VInt 9L));
  check "curried application" []
    (apply (apply (lambda "x" (lambda "y" (bin Add (id "x") (id "y")))) (int 2)) (int 5))
    (Ok (VInt 7L));
  check "function evaluated first" [] (apply (id "function") (id "argument"))
    (Error (Unbound_variable "function"));
  check "argument evaluated before non-function error" [] (apply (int 1) (id "argument"))
    (Error (Unbound_variable "argument"));
  check "non-function application" [] (apply (int 1) (int 2))
    (Error (Non_function_application (VInt 1L)));
  check "body error" [] (apply (lambda "x" (id "missing")) (int 2))
    (Error (Unbound_variable "missing"));
  check "empty list" [] (unlocated (List_literal [])) (Ok (VList []));
  check "nested lists and order" []
    (unlocated (List_literal [int 1; unlocated (List_literal [int 2; int 3]); int 4]))
    (Ok (VList [VInt 1L; VList [VInt 2L; VInt 3L]; VInt 4L]));
  check "list contains closure" ["x", VInt 3L] (unlocated (List_literal [lambda "y" (id "x")]))
    (Ok (VList [VClosure ("y", id "x", ["x", VInt 3L])]));
  check "first list error" [] (unlocated (List_literal [int 1; id "first"; id "second"]))
    (Error (Unbound_variable "first"));
  let program = parse "render let x = 3 in if x < 5 then x * 2 else 0" in
  check "parsed program" [] program.render (Ok (VInt 6L));
  let program = parse "render let x = 3 in let f = fn (y : Int) -> x + y in [f 1; f 2]" in
  check "parsed functions and lists" [] program.render (Ok (VList [VInt 4L; VInt 5L]));
  let program = parse "render text (show 1)" in
  check "parsed nested pure builtins" [] program.render (Ok (VUI (UIText "1")));
  let maximum = parse "render 4611686018427387903 + 1" in
  check "integer addition wraps at 63 bits" [] maximum.render (Ok (VInt (-4611686018427387904L)));
  let minimum = parse "render (-4611686018427387904) - 1" in
  check "integer subtraction wraps at 63 bits" [] minimum.render (Ok (VInt 4611686018427387903L));
  let product = parse "render 4611686018427387903 * 2" in
  check "integer multiplication wraps at 63 bits" [] product.render (Ok (VInt (-2L)))
