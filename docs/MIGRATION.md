# From 0.1 to 0.2

What a program that uses Rally has to change. One line for each change; the manual says the rest.

## Windows

- `open-window` gives a value of its own type: `window?` tells one, and it prints with its title. The functions that take a
  window take nothing else.
- On a closed window, only `window-close!`, `window-request-close!` and `window-closed?` may be called. `window-resize!`,
  `set-window-title!` and `window-to-front!` did nothing there, and `ask-choice` and `choose-file` took another window; now
  they raise a contract error, as everything else does. Ask `window-closed?` first where a window may have closed meanwhile.
