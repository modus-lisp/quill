# quill

A terminal line editor in pure Common Lisp. No FFI, no dependencies.

```lisp
(let ((h (quill:make-history :file "~/.myapp-history")))
  (multiple-value-bind (text status)
      (quill:read-line-edited :prompt "> " :history h)
    ...))   ; status is :ok, :eof (C-d on an empty line) or :interrupt (C-c)
```

- Emacs keys: C-a/C-e, M-b/M-f, C-k/C-u/C-w/M-d with a kill ring that accumulates, C-y, C-t
- Multi-line input: C-j inserts a newline, Enter submits; up/down move between lines
  and fall through to history at the first/last line
- History that survives restarts (multi-line entries stay one entry), C-r reverse search
- Bracketed paste: a pasted block is inserted whole and never submits itself
- Completion (`:completer`), paren matching, wide characters, prompts with colour
- When stdin isn't a terminal it's a plain `read-line`, so piped sessions work unchanged

Keys are bound with `(quill:bind keymap key command)` on a copy of `*default-keymap*`;
a command is any function of the session.

## A terminal that isn't stdin

`:input` reads from any byte source instead: an SSH channel, a window drawing a terminal
in the same image.  It is a function `(&optional timeout)` returning the next byte, or NIL
when `timeout` seconds pass first or the input has ended.  Nothing touches this process's
terminal then (no raw mode; Ctrl-Z rings the bell), and `:width` may give the width rather
than asking the terminal.

```lisp
(quill:read-line-edited :prompt "> " :input #'next-byte :output channel-stream :width 80)
```

## Porting

Everything is portable CL except `src/port.lisp`: raw mode, a timed one-byte read, and
isatty. The terminal's width is asked of the terminal itself (a cursor-position report),
so no ioctl is needed. SBCL is implemented; other Lisps need those few functions.

## Tests

```sh
bin/test               # pure layers + whole sessions from byte strings; no terminal needed
python3 t/pty-test.py  # under a real pseudo-terminal, by hand
```

`bin/test` runs `(asdf:test-system "quill")` and exits 0 only if every check passed. It
is a Lisp file that runs on `$LISP` (default `sbcl`): `LISP=modus bin/test`.
`t/pty-test.py` needs a pseudo-terminal and Python, so it is not part of `bin/test` or
CI; it starts `$LISP` too.
