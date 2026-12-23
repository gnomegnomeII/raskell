" Raskell ftplugin
setlocal commentstring=#\ %s
setlocal shiftwidth=2
setlocal expandtab
setlocal suffixesadd=.rhs,.rk

if executable('raskell')
  setlocal makeprg=raskell\ --typecheck\ %
  setlocal errorformat=%f:%l:%c:\ error:\ %m,error:\ %m
endif
