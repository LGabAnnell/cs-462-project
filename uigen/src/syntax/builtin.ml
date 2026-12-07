type t = Show | Text | Button | Column | Row | Dyn | Map | Map2 | MapE | FilterE | MergeWith | Fold | Hold | Snapshot

let name = function
  | Show -> "show"
  | Text -> "text"
  | Button -> "button"
  | Column -> "column"
  | Row -> "row"
  | Dyn -> "dyn"
  | Map -> "map"
  | Map2 -> "map2"
  | MapE -> "mapE"
  | FilterE -> "filterE"
  | MergeWith -> "mergeWith"
  | Fold -> "fold"
  | Hold -> "hold"
  | Snapshot -> "snapshot"

let of_name =
  let all = [Show; Text; Button; Column; Row; Dyn; Map; Map2; MapE; FilterE; MergeWith; Fold; Hold; Snapshot] in
  fun value -> List.find_opt (fun builtin -> name builtin = value) all

type arity = One | Two | Three

let arity = function
  | Show | Text | Column | Row | Dyn -> One
  | Button | Map | MapE | FilterE | Hold -> Two
  | Map2 | MergeWith | Fold | Snapshot -> Three

let is_reactive = function
  | Map | Map2 | MapE | FilterE | MergeWith | Fold | Hold | Snapshot -> true
  | Show | Text | Button | Column | Row | Dyn -> false
