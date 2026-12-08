" Scrollback pager for kitty (scrollback_pager in kitty.conf).
" kitty pipes the scrollback (with ANSI colors) to `vim -`, and sets g:kitty_top to the
" line that was at the top of kitty's view. We render it in a terminal buffer so the colors
" show, then put that line at the top so the pager opens where kitty was scrolled to.
"
" Select with v / V / ctrl-v; y copies to the system clipboard (clipboard=unnamed) and
" closes the pager. q closes without copying.

let s:file = tempname()
silent execute 'write! ' . fnameescape(s:file)
execute 'terminal ++curwin cat ' . fnameescape(s:file)

" Wait for cat to finish so every line is in the buffer before jumping.
let s:job = term_getjob(bufnr())
while job_status(s:job) ==# 'run'
  sleep 10m
endwhile
call term_wait(bufnr())
call delete(s:file)

let s:top = max([1, get(g:, 'kitty_top', line('$'))])
execute 'normal! ' . s:top . 'Gzt'

nnoremap <buffer> q :qa!<CR>
xnoremap <buffer> y y:qa!<CR>
