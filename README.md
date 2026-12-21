# Rally

A widget toolkit for Racket: a retained element tree with properties, layout (row, column, grid),
element styles, signals and keyed views, an accessibility tree, inline input-method composition, and
elements such as a text field, a list view for 100,000 rows, a choice and a scroll area. It draws through
`racket/draw`, in windows opened by its own native hosts (AppKit on macOS, GTK 4 on Linux, Win32 on Windows),
with a headless host for tests. It is developed for
macOS, Windows and Linux (GNOME) and is the GUI framework of the [Rackmac](https://github.com/marctjones/rackmac)
editor, but requires nothing of it.

Its default theme is Fluent-inspired: colour tokens imported from Avalonia's Fluent 2 theme, in
light, dark and high contrast, with density and per-system axes, Inter bundled, and a subset of
Fluent UI System Icons. See THIRD-PARTY-NOTICES.md for their licences.

Early work: the API is not stable. The design, as built and as it is changing, is in
[docs/DESIGN.md](docs/DESIGN.md).

## Install

Rally needs `rackmac-text`, the text model its text field edits, which lives in Rackmac's repository:

```sh
raco pkg install --auto "https://github.com/marctjones/rackmac.git?path=rackmac-text#main"
raco pkg install --auto https://github.com/marctjones/rally.git
```

## Develop

```sh
git clone https://github.com/marctjones/rally.git
cd rally
raco pkg install --auto "https://github.com/marctjones/rackmac.git?path=rackmac-text#main"
raco test tests
```

## License

MIT, see [LICENSE](LICENSE).
