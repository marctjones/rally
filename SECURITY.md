# Security

Rally is pre-release software developed by one person. This page says how to report a vulnerability, what Rally
protects and from whom, and what it does not.

## Reporting a vulnerability

Report it privately through GitHub: on this repository's **Security** tab, choose
[**Report a vulnerability**](https://github.com/marctjones/rally/security/advisories/new). Please don't open a public issue
for it. Include the commit you tested, your operating system, and the smallest steps or file that shows the problem.

Expect an acknowledgement within a week. A confirmed problem gets a fix on `develop` and an advisory naming you, unless
you ask not to be named. There is no bug bounty.

## Supported versions

Fixes land on `develop`. No older version is maintained.

## What Rally protects

Rally is a library in the program that uses it. It can do what that program can do, and it is no sandbox: code a program
loads, live reload's included, is trusted as the program itself is. What Rally takes from outside the program, such as
text, pictures, the clipboard, dragged data, dropped files and kept settings, is data. None of it is run.

**Out of scope.** Someone who already controls the person's operating-system account, and code the person or the program
chose to run.

## Boundaries

| Boundary | Risk | What holds it |
|---|---|---|
| The platform calls back into Rally (host callbacks) | An error or a re-entrant call inside a system callback takes the process down | Callbacks are made by one guarded form, which catches what they raise (`rally/private/host/native/callback.rkt`, #117) |
| Foreign calls | A mistake corrupts memory | They are kept to the hosts (`rally/private/host/`), the drawing backend (`rally/private/drawing/skia/`), a few modules of `rally/private/base/` and `drawing/`, `rally/platform/` and the Rust libraries in `native/` |
| Between the driver and a system host | A host gives the driver a value it does not expect | The host interface is a contract (`rally/private/host/native/backend.rkt`, #118) |
| Pictures from files, the clipboard and drags | A small file that says it has billions of pixels takes all memory | The size is checked against `current-picture-limit` before room is made for the pixels (#410). The Mac's TIFFs are checked before the system converts them |
| Styled text from the clipboard and drags (HTML, RTF) | Text made to exhaust memory, or to fetch or run something | Nothing in it is fetched or run, and only links of a few kinds are kept. A text of more than 4 million characters, or nested more than 256 deep, is not read as styled text; ranges and cells have limits too (`rally-text/text-runs.rkt`, `html.rkt`, `rtf.rkt`) |
| Views described as data (`rally/description`) | A description that is malformed or enormous | It is checked and refused whole; `rally/private/tree/view-values.rkt` has the limits. A program can keep keys from a view (`#:kept-keys`, #407). A view that is slow to lay out or paint still holds up its window |
| Kept files (settings, recovery copies) | A changed file runs code when read | They are read with Racket's reader, which by default loads no `#reader` or compiled code; a file that cannot be read is ignored |
| Applications made with `raco rally-bundle` | A download that nobody can check | They are unsigned; the manual says how a publisher signs them. The description file is read, not run, but the program it names is compiled, which runs that program's macros |

## Known gaps

- Foreign calls and the Rust libraries have had no security review.
- Plain text from outside, dropped files and kept files have no size limits of Rally's own. A picture is decoded in the program's own process.
- Nothing is signed.
