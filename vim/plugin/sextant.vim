" Optional Vimspector integration. No user keybindings or project files needed.
if exists('g:loaded_sextant_debug') || has('nvim')
  finish
endif
let g:loaded_sextant_debug = 1

function! s:debug(socket) abort
  let exe = get(g:, 'sextant_program', 'sextant')
  if !executable(exe)
    echoerr 'Build Sextant and set g:sextant_program to the absolute executable path.'
    return
  endif
  if empty(a:socket) && (&modified || !filereadable(expand('%:p')))
    echoerr 'Save the Lisp file before debugging.'
    return
  endif
  let adapter = empty(a:socket) ? [exe, '--dap'] : [exe, '--connect-runtime', fnamemodify(a:socket, ':p')]
  let g:vimspector_adapters = get(g:, 'vimspector_adapters', {})
  let g:vimspector_adapters.sextant = {'command': adapter}
  let config = empty(a:socket) ? {'request': 'launch', 'program': expand('%:p')} : {'request': 'attach'}
  let config.type = 'sextant'
  call vimspector#LaunchWithConfigurations({'Sextant': {
        \ 'adapter': 'sextant', 'configuration': config,
        \ 'breakpoints': {'exception': {'errors': 'Y'}}}})
endfunction

command! SextantLaunch call s:debug('')
command! -nargs=1 -complete=file SextantAttach call s:debug(<q-args>)
command! -nargs=+ SextantEval call vimspector#EvaluateConsole(<q-args>)
