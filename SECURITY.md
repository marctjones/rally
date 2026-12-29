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

Rally is a library in the program that uses it. It can do what that program can do, and it holds nothing back from code that the program
loads, live reload's included: that is trusted as the program itself is. Work on what a stranger made belongs in a process of its own, which
`launch-sandboxed-worker` starts (`rally/platform/processes`). What Rally takes from outside the program, such as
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
| A picture made to use a fault in the decoder | It takes over the program that shows it | A program that asks for it has pictures decoded in a sandboxed worker (`rally/pictures`, #445). Its answer is a size and pixels, checked before they are used; a worker that crashes, stalls or answers nonsense is ended. One worker decodes many pictures, so one that is taken over can falsify later ones until it ends |
| A sandboxed worker (`launch-sandboxed-worker`, #414) | A program that a stranger's file has taken over reads the person's files, or sends them away | The system holds it to the files it was given, with no network, no second process and none of the program's environment: Landlock and seccomp on Linux, an AppContainer and a job on Windows, `sandbox-exec` on macOS (`native/rally-sandbox/`, `rally/platform/private/sandbox.rkt`). Where one of these is missing, nothing is started. The manual says what is not held, under "Workers in a Sandbox" |
| A web page (`rally/web-page`, #673) | A page reaches the program or the person's files, or leads the window to another site | It is shown by a program of its own, with nothing that the page could call. It goes to named sites only, and gets no permission, download or second window. The system's web view holds it in a sandbox; where that can't start, no page is shown. What a page loads from other servers is not held back, as in any browser. Code that broke out of the web view's sandbox would have the person's rights, though not the program's memory |
| Text from the clipboard and drags | A text that takes all memory | One of more than `current-text-limit` characters, 20 million, is left out before it is copied, in every form (#440) |
| Styled text from the clipboard and drags (HTML, RTF) | Text made to exhaust memory, or to fetch or run something | Nothing in it is fetched or run, and only links of a few kinds are kept. A text of more than 4 million characters, or nested more than 256 deep, is not read as styled text; ranges and cells have limits too (`rally-text/text-runs.rkt`, `html.rkt`, `rtf.rkt`) |
| Views described as data (`rally/description`) | A description that is malformed or enormous | It is checked and refused whole; `rally/private/tree/view-values.rkt` has the limits. A program can keep keys from a view (`#:kept-keys`, #407). A view that is slow to lay out or paint still holds up its window |
| Kept files (settings, recovery copies) | A changed file runs code when read | They are read with Racket's reader, which by default loads no `#reader` or compiled code; a file that cannot be read is ignored. One of more than 16 MB, or 1 MB for a recovery copy's description, is not read (#440) |
| A door (`rally/door`, #366, #441) | A program that nobody expected, or a model that a text in a window misleads, does what the person at it can | There is none until the program opens it. It listens on this computer alone, and a client needs a token from a file that only the person can read. With `#:ask` the person is asked about each, by a name that nobody checks; the answer is for that client, and not for others that say the name. The system's alerts are not in it, and `door-read-only` keeps a part from it. A program that runs as the same person is not held back |
| A scripting prompt (`rally-kit/scripting`, #443) | Somebody talks the person into pasting a script that does harm | A script has the application's listed commands and nothing else; it is interpreted, not evaluated by Racket. It is off until the person says yes to an alert, and a paste of several lines is asked about. What a command allows is the application's to decide |
| Applications made with `raco rally-bundle` | A download that nobody can check | They are unsigned; the manual says how a publisher signs them. The description file is read, not run, but the program it names is compiled, which runs that program's macros |

## Known gaps

- The foreign calls and the Rust libraries were reviewed for 0.19 (#440), by Claude and not by a person or an outside firm. `racket rally-tools/foreign-calls.rkt --all` lists the calls.
- A picture is decoded in the program's own process unless the program sets a `current-picture-worker` (#445). With one, a TIFF pasted on macOS is still converted by the system in the program. A dropped file is the program's to open: Rally gives its path, and `request-picture` reads a picture apart.
- The sandbox for workers is new in 0.19. On macOS it rests on `sandbox-exec`, which Apple calls deprecated.
- The door's question and the scripting prompt (#441, #443) were reviewed by Claude and not by a person or an outside firm.
- Nothing is signed.
