# Rally

Rally is a widget toolkit for Racket with its own windows on macOS (Cocoa), Linux (GTK 4) and Windows,
drawn with Skia (`native/rally-skia`). It needs nothing from Rackmac. Breaking changes are fine until the stable release.

- Design: `docs/DESIGN.md`. Keep it in step with the code. The manual is `scribblings/rally.scrbl`.
- Public modules: `rally`, `rally/editor`, `rally/draw`, `rally/element`, `rally/test`, `rally/description`,
  `rally/door`, `rally/door-client`.
  The layers are in `docs/DESIGN.md` and `tests/rally-layering-test.rkt`; a new module gets a row there.
- `rally-text/` is the text model (racket/base only). `rally-platform/` is the OS services package.
- Racket 9.3 is installed. Never build or install Racket.

## Build. Don't test.

- `nice raco make -j 2 <the files you changed>`
- Don't run tests or checks of any kind: no test files, suites, manual test, window checks, benchmarks or timings,
  not even one quick one. This overrides the idiomatic-racket skill where it asks for `raco test` to pass.
- When it compiles, merge into `develop` and push at once, and say that it wasn't tested.
- Tests run only when Marc asks for them in words, or as part of a merge to `main` or a release on his word.
- Tests never open a window on Marc's Mac. Never set `RALLY_ON_SCREEN` or `RALLY_HIDDEN`, unless he asks.
- Don't build or test while an Excise performance test is running.

## Never

- Open pull requests, or wait for or start GitHub CI. The exception is releases: `.github/workflows/libraries.yml`
  builds and checks what gets released, on macOS, Linux and Windows (Marc, 2026-12-22); and tests, when Marc asks for them:
  a tag `try-all-N` runs them on all three, `try-macos-N`, `try-linux-N` or `try-windows-N` on one (Marc, 2026-12-23).
  Never make anything run on every push.
- Require `racket/gui`.
- Leave files behind: a test that makes temporary files requires `tests/temp.rkt` first.

Use the LSP tool (racket-langserver) for definitions, references and hover in `.rkt` files.
