" Raskell ftplugin
setlocal commentstring=#\ %s
setlocal shiftwidth=2
setlocal expandtab
setlocal suffixesadd=.rhs,.rk

if executable('raskell')
  setlocal makeprg=raskell\ --typecheck\ %
  " raskell reports errors as `error: line N: message`; keep a
  " file:line:col form first for compiler-style output.
  setlocal errorformat=%f:%l:%c:\ error:\ %m,error:\ line\ %l:\ %m,error:\ %m
endif
