" vim -Nu NONE -n -i NONE -es -S tests/client.vim
execute 'set rtp^=' . fnameescape($VIMSPECTOR)
execute 'set rtp^=' . fnameescape(getcwd() . '/vim')
set lines=55 columns=190
let g:sextant_program = $SEXTANT
runtime plugin/vimspector.vim
" Vim 9.2 raises E495 for <afile> on Vimspector's unnamed scratch buffers
" in Ex mode. Suppress just that callback in this batch process.
set eventignore=BufNew
runtime plugin/sextant.vim
edit tests/debug-fixture.lisp
let g:jumped = 0
au User VimspectorJumpedToFrame let g:jumped=1
SextantLaunch
for n in range(140)
  sleep 50m
  if g:jumped | break | endif
endfor
call assert_equal(1, g:jumped)
if g:jumped
  let frame = py3eval('_vimspector_session._stackTraceView.GetCurrentFrame()')
  call assert_equal('FIXTURE-FAILURE', frame.name)
  call assert_match('(error ', getbufline(bufnr(frame.source.path), frame.line)[0])
endif
call vimspector#Reset()
sleep 100m
if !empty(v:errors)
  for msg in v:errors | echomsg msg | endfor
  cquit
endif
qa!
