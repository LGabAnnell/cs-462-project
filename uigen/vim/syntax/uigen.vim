if exists('b:current_syntax')
  finish
endif

syntax keyword uigenKeyword let event render in fn
syntax keyword uigenConditional if then else
syntax keyword uigenType Int Bool String UI Unit List Behaviour Event
syntax keyword uigenBoolean true false
syntax keyword uigenBuiltin show text column row dyn button map mapE filterE hold map2 mergeWith fold snapshot
syntax match uigenNumber /\<[0-9]\+\>/
syntax match uigenOperator /->\|==\|[=+*<^:-]/
syntax region uigenString start=/"/ skip=/\\["\\]/ end=/"/ contains=uigenEscape
syntax match uigenEscape /\\["\\ntr]/ contained

highlight default link uigenKeyword Keyword
highlight default link uigenConditional Conditional
highlight default link uigenType Type
highlight default link uigenBoolean Boolean
highlight default link uigenBuiltin Function
highlight default link uigenNumber Number
highlight default link uigenOperator Operator
highlight default link uigenString String
highlight default link uigenEscape SpecialChar
let b:current_syntax = 'uigen'
