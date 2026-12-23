" Raskell commands shared by all Raskell buffers.
"
"   :RaskellCheck [file]   type check (defaults to the current file) and load
"                          the result into the quickfix list
"
" No :RaskellFmt command: raskell has no formatter yet.
if exists('g:loaded_raskell_plugin')
  finish
endif
let g:loaded_raskell_plugin = 1

let s:save_cpo = &cpo
set cpo&vim

let s:errorformat = 'error:\ line\ %l:\ %m,error:\ %m,%-G%.%#'

function! s:Executable() abort
  return get(g:, 'raskell_executable', 'raskell')
endfunction

function! s:Check(args) abort
  if &filetype !=# 'raskell'
    echohl ErrorMsg
    echomsg 'RaskellCheck: only available in Raskell buffers'
    echohl None
    return
  endif

  let l:file = empty(a:args) ? expand('%') : a:args
  if empty(l:file)
    echohl ErrorMsg
    echomsg 'RaskellCheck: no file name'
    echohl None
    return
  endif

  let l:cmd = printf('%s --typecheck %s', shellescape(s:Executable()), shellescape(l:file))
  let l:output = system(l:cmd)
  let l:shell_error = v:shell_error

  let l:saved_efm = &l:errorformat
  try
    let &l:errorformat = s:errorformat
    cgetexpr split(l:output, "\n")
  finally
    let &l:errorformat = l:saved_efm
  endtry

  if empty(getqflist())
    echo l:shell_error == 0 ? 'Raskell: no errors' : 'Raskell: no quickfix entries'
  else
    botright cwindow
  endif
endfunction

command! -nargs=* -complete=file RaskellCheck call s:Check(<q-args>)

let &cpo = s:save_cpo
unlet s:save_cpo
