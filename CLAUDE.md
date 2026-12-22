# Rally

Rally is a widget toolkit for Racket, drawn through racket/draw. It requires nothing of Rackmac; Rackmac
depends on it (Rackmac has this repository as a submodule at `rally/`).

- Design: `docs/DESIGN.md` (as built, the core redesign's changes, the idiom rules). Keep it in step with the code.
- Layers: see `docs/DESIGN.md` section 3, the header of `main.rkt` and `tests/rally-layering-test.rkt`. A new module gets a layer
  in that test's table. Nothing here may require racket/gui.
- `rally-text/` is the text model (ropes, changes, undo, markers, decorations): racket/base only, nothing of Rally.
  Rally's modules reach it through `text-lib.rkt`.
- Tests: `raco test tests rally-text/tests` (Linux needs a display: prefix `xvfb-run -a`).
  On a Mac nothing in them opens a window unless `RALLY_ON_SCREEN=1` or `RALLY_HIDDEN=1` is set; set one only when the person at the Mac asked for it.
- Use the LSP tool (racket-langserver, enabled in `.claude/settings.json`) for definitions,
  references and hover in `.rkt` files.
- Milestones (Rally M0-M7) and issues live in this repository.
