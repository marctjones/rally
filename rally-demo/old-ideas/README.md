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
- **`fieldbook/`**: a small FileMaker on paths that FileMaker didn't take: a typed name makes the relation, the form is changed where it is
  used, a result says how it came about, the whole file can be seen as it was, other programs can change the file ([FORMAT.md](fieldbook/FORMAT.md)), and
  an assistant only proposes. `racket rally-demo/old-ideas/fieldbook/fieldbook.rkt [file]`. The assistant is a stand-in that counts and compares; no service is called.
- **`base/`**: things with an identity, facts that are proposed or confirmed, and steps with authors, as one immutable value; its file; formulas that keep their reasons; and putting two copies together. No window.
- **`rules/`**: rules over confirmed facts with Racket's Datalog, and the reasons for each answer.

From a checkout, compile first, or the first start takes a minute: `raco make rally-demo/old-ideas/*/*.rkt`.

Tests: `RALLY_HOST=headless raco test rally-demo/old-ideas/*/*-test.rkt`. They need no screen.
