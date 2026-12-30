# Demos of old ideas

Sample programs that try ideas of older systems on Rally. They are no part of the toolkit, and what they hold in common is in `base/`.

- **`card-file/`**: cards as in HyperCard, lines that file themselves as in Lotus Agenda, and links that both ends know.
  `racket rally-demo/old-ideas/card-file/card-file.rkt [file]`. Without a file it opens a sample; all names in it are invented.
- **`cardstock/`**: a HyperCard for now. You start with an empty card, draw on it and use it, in one window.
  `racket rally-demo/old-ideas/cardstock/cardstock.rkt [file]`, or `--sample` for the cut list of a small workshop. More about it below.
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

## Cardstock

What HyperCard did best was that using and building were one thing. That is kept, and what has changed since is added.

- **Use and Build are a switch.** Build, then draw fields, buttons, words, lines, frames, ovals and pencil strokes on the card, move them and size them, with
  the mouse or with Tab, the arrows and Shift with the arrows. Then use the same card. A part is on every card of its kind, or on one card only.
- **One script language**, a line for each thing: `set Due to today + 14`, `for each Cut where Sawn is no`, `show left & " pieces"`. A button has a script, and so has a kind of
  card (`when the card opens`, `when Status changes`). A script that can't run says which line and why, while you type it. What a script does is one step, which Undo takes back,
  and one that stops half way has done nothing. All statements are in `cardstock/tools.rkt`, at the end. The line at the foot of the window runs a script line at once.
- **An assistant proposes and you decide.** Write "add a due date and warn me a week before" at the foot. A field and a short script come back, each to be
  changed, accepted or refused by itself. The built-in helper is no AI: it knows a few sentences and calls no service. A real assistant comes in through
  *Let an Assistant In*: for Claude Code, `claude mcp add cardstock -- racket /full/path/to/cardstock/assistant.rkt`. It reads the whole stack while that is on, so
  what is in the stack goes to whoever runs the assistant. It can propose, and it has no tool to accept, press or change anything.
- **Cards are records.** The same ones show as a card, a table or a calendar. A field can be worked out from others, as `sum of Pieces of Cuts`.
- **A script reaches nothing outside the stack without a yes.** It asks for each file (`.txt`, `.csv` or `.md`, beside the stack) and each `https` address, once or until
  the window closes. The settings of a kind of card list what its scripts may ask for. A yes is never saved in the file. A script has limits on its work and on the size of what it makes.
- **What can be done to a thing is in its menu.** Right-click a part on the card, a row of the table, an entry of the calendar or a proposal. The line at the foot of the
  window says what a click does there.
- **Undo is Rally's** (`rally/work`). Every step has its author, an assistant's too, and any one step can be taken back by itself from the list under Steps, unless something else stands on it.
- **A stack is one JSON file**: the things that are there, and the steps that led to them (`base/things.rkt`). It keeps what was deleted, so give away the one that
  *Save a Copy Without History* makes. *Bring In Another Copy* puts two copies together: what only one changed is
  taken, and what both changed waits at the right for you to choose. A file is checked when it is opened.
- **A card fits its window.** In a narrow one, or with large letters, the parts stand one under the other in the order in which they are read.

Not there yet: pictures, sound, links in a text, a script that draws, and stacks that use each other. `cardstock/pictures.rkt FOLDER` makes pictures of it.
