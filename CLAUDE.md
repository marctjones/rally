# Rally

Rally is a widget toolkit for Racket with its own windows on macOS (Cocoa), Linux (GTK 4) and Windows,
drawn with Skia (`native/rally-skia`). It needs nothing from Rackmac. It is a beta, and no 1.0 is planned: breaking changes are fine,
but a public name changes only to fix a real problem, with a line in `docs/MIGRATION.md`,
and a stable one (`stable` in `rally-tools/surface.rktd`) only accepts more: anything else needs Marc's word for that name (Marc, 2026-12-30).

- Design: `docs/DESIGN.md`. Keep it in step with the code. The manual is `rally/scribblings/rally.scrbl`.
- Public modules: `rally`, `rally/grid`, `rally/dock`, `rally/documents`, `rally/print`, `rally/records`, `rally/work`, `rally/app`, `rally/scripts`, `rally/forms`, `rally/transfer`, `rally/system`, `rally/sign-in`, `rally/startup`, `rally/web-page`, `rally/owners`,
  `rally/editor`, `rally/text`, `rally/draw`, `rally/objects`, `rally/diagram`, `rally/pictures`, `rally/element`, `rally/test`, `rally/description`,
  `rally/describe`, `rally/dev`, `rally/live`, `rally/door`, `rally/door-tools`, `rally/door-client`, `rally/door-mcp`, `rally/extensions`, `rally/extension-program`, `rally/prompt`. Everything else of Rally's is in `rally/private/`, a folder for each layer.
  The layers are in `docs/DESIGN.md` and `rally-tests/rally-layering-test.rkt`; a new module goes into the folder of its layer.
  A new public name goes into `rally-tools/surface.rktd`, and then `racket rally-tools/surface.rkt facades`.
- `rally-text/` is the text model (racket/base only). `rally/platform/` has the OS services.
- Racket 9.3 is installed on Marc's Mac. Never build or install Racket there. A cloud machine may install the official 9.3 from
  racket-lang.org, to compile Rally and run its tests there (Marc, 2026-12-24).

## How work is done

- Follow the idiomatic-racket skill. Fix root causes, not symptoms.
- Work on a branch from `develop`, merge it into `develop` and push, all yourself. `develop` moves to `main` only when Marc says so.
- A feature is not done until the gallery (`rally-demo/gallery.rkt`) shows it.
- A change that a user of Rally would notice gets a line under "Unreleased" in `CHANGELOG.md`, with its issue number, in the same commit.
  When it makes `README.md` wrong, correct that there too (Marc, 2026-12-24).
- A release turns "Unreleased" into its own section, with its date, how to install it and what was and was not run, and starts a new empty one.
  Read all of `README.md` then: the version, what Rally has, what it needs, the modules and the demos.
- Search the issues before you file one. File one for a bug you leave or a workaround you ship (label `tech-debt`).
- Add no hooks, gates, checking scripts or process rules.

## Build. Don't test.

- `nice raco make -j 2 <the files you changed>`
- Don't run tests or checks of any kind: no test files, suites, manual test, window checks, benchmarks or timings,
  not even one quick one. This overrides the idiomatic-racket skill where it asks for `raco test` to pass.
- When it compiles, merge into `develop` and push at once, and say that it wasn't tested.
- Tests run only when Marc asks for them in words, or as part of a merge to `main` or a release on his word.
- The exception is a quick run: the test files that a change touches, on GitHub's macOS, Linux and Windows, while the change is being made
  (Marc, 2026-12-25). `docs/RELEASING.md` says how to start one, and how a release is tested.
- Tests never open a window on Marc's Mac. Never set `RALLY_ON_SCREEN` or `RALLY_HIDDEN`, unless he asks.
- Don't build or test while an Excise performance test is running.

## Never

- Open pull requests, or wait for or start GitHub CI. The exception is releases: `.github/workflows/libraries.yml`
  builds and checks what gets released, on macOS, Linux and Windows (Marc, 2026-12-22); and tests, when Marc asks for them:
  a tag `try-all-N` runs them on all three, `try-macos-N`, `try-linux-N` or `try-windows-N` on one (Marc, 2026-12-23);
  and measuring how fast typing is, only when Marc asks for a measurement: a tag `bench-all-N`, `bench-linux-N` or
  `bench-windows-N` (Marc, 2026-12-24).
  Never make anything run on every push.
- Require `racket/gui`.
- Leave files behind: a test that makes temporary files requires `rally-tests/temp.rkt` first.

Use the LSP tool (racket-langserver) for definitions, references and hover in `.rkt` files.
