# Demos of old ideas

Sample programs that try ideas of older systems on Rally. They are no part of the toolkit, and what they hold in common is in `base/`.

- **`card-file/`**: cards as in HyperCard, lines that file themselves as in Lotus Agenda, and links that both ends know.
  `racket rally-demo/old-ideas/card-file/card-file.rkt [file]`. Without a file it opens a sample; all names in it are invented.
- **`records/`**: records seen as a form, a list or a table, after FileMaker, in two demos.
  `racket rally-demo/old-ideas/records/two-copies.rkt`: two people's copies, changed apart and brought together, as in Lotus Notes.
  `racket rally-demo/old-ideas/records/what-follows.rkt`: what follows from the records by rules, and why. A sample, not legal advice.
- **`gopher/`**: menus over TCP, as Gopher had them, by which one program reads what another holds.
  Turn on Share on This Computer in the card file, in What Follows or in both, then run `racket rally-demo/old-ideas/gopher/browser.rkt`.
  `curl gopher://127.0.0.1:7070/` shows the same cards, and port 7071 the records. Sharing is off at first, listens on this computer only and changes
  nothing. There is no password: while it is on, every program on this computer can read what is shared. A card marked Private is left out,
  with every line that is about it or names it, but its name still shows where another card's note has it.
- **`signed-menus/`**: Gopher's idea for people and AI agents: menus of a few kinds of thing, each item with its author, version, license and signature.
  `racket rally-demo/old-ideas/signed-menus/serve.rkt` serves an invented firm's site to this computer at four kinds of door, Gopher with Gopher+,
  Gemini and HTTP, and prints the site's key. An agent gets it over MCP:
  `racket rally-demo/old-ideas/signed-menus/bridge.rkt --key KEY --under /licenses http://127.0.0.1:7080`. It can read and make plans; only a person, with
  `approve.rkt`, has one carried out. `minisign` checks what was signed.
  A paid text shows everybody its beginning. At `/.passes` a subscriber makes a pass for an assistant, for some places, so many texts and so many days,
  and the bridge takes it with `--pass-file`; the assistant never sees it. The sign-in to try is printed too.
  `measure.rkt` shows what the same menu costs at each door. No window, and nothing of Rally but its MCP server. The two tokens
  that `serve.rkt` prints are there to be tried and protect nothing.
- **`base/`**: things with an identity, facts that are proposed or confirmed, and steps with authors, as one immutable value; its file; and putting two copies together. No window.
- **`rules/`**: rules over confirmed facts with Racket's Datalog, and the reasons for each answer.

From a checkout, compile first, or the first start takes a minute: `raco make rally-demo/old-ideas/*/*.rkt`.

Tests: `RALLY_HOST=headless raco test rally-demo/old-ideas/*/*-test.rkt`. They need no screen.
