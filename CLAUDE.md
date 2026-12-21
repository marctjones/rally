# Rally

Rally is a widget toolkit for Racket, drawn through racket/draw. It requires nothing of Rackmac; Rackmac
depends on it (Rackmac has this repository as a submodule at `rally/`).

- Layers: see the header of `main.rkt` and `tests/rally-layering-test.rkt`. A new module gets a layer
  in that test's table. Only `host/gui/` may require racket/gui.
- Rally needs the `rackmac-text` package (`text-lib.rkt`): a sibling `../rackmac-text` directory when
  this is Rackmac's submodule, otherwise the installed collection.
- Tests: `raco test tests` (Linux needs a display: `xvfb-run -a raco test tests`).
- Use the LSP tool (racket-langserver, enabled in `.claude/settings.json`) for definitions,
  references and hover in `.rkt` files.
- Milestones (Rally M0-M7) and issues live in this repository.
