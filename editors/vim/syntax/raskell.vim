" Raskell syntax highlighting
if exists("b:current_syntax")
  finish
endif

syn keyword rshellKeyword if then else case of let in where def end do while for unless class module import mut var try catch throw lazy force return when rescue begin attr self
syn keyword rshellDecl class module import
syn keyword rshellBool true false nil
syn match rshellComment "#.*$" contains=rshellTodo
syn match rshellComment "--.*$" contains=rshellTodo
syn keyword rshellTodo contained TODO FIXME XXX
syn match rshellNumber "\<\d\+\(\.\d\+\)\?\>"
syn match rshellType "\<[A-Z][A-Za-z0-9_]*\>"
syn match rshellSymbol ":[a-zA-Z_][a-zA-Z0-9_?!]*"
syn match rshellGlobal "\$[a-zA-Z_][a-zA-Z0-9_]*"
syn match rshellIvar "@[a-zA-Z_][a-zA-Z0-9_]*"
syn region rshellString start=/"/ skip=/\\\\"/ end=/"/
syn region rshellString start=/'/ skip=/\\\\'/ end=/'/
syn match rshellOperator "[+*/%=<>!&|^~.:-]\+"
syn match rshellFunction "\<[a-z_][a-zA-Z0-9_]*\>\(\s*:\)\@!"
syn region rshellBlock start="{" end="}" fold transparent

hi def link rshellKeyword Keyword
hi def link rshellDecl Keyword
hi def link rshellBool Boolean
hi def link rshellComment Comment
hi def link rshellTodo Todo
hi def link rshellNumber Number
hi def link rshellType Type
hi def link rshellSymbol Constant
hi def link rshellGlobal Identifier
hi def link rshellIvar Identifier
hi def link rshellString String
hi def link rshellOperator Operator
hi def link rshellFunction Function

let b:current_syntax = "raskell"
