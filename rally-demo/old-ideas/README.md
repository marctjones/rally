# Samples after old ideas

Three programs that try ideas of older systems on Rally. They are samples to use and to read, and no part of the toolkit. All names in them are invented.

- **`card-file/`**: cards as in HyperCard, lines that file themselves as in Lotus Agenda, and links that both ends know.
  `racket rally-demo/old-ideas/card-file/card-file.rkt [file]`
- **`cardstock/`**: a HyperCard for now. You start with an empty card, draw on it and use it, in one window.
  `racket rally-demo/old-ideas/cardstock/cardstock.rkt [file]`, `--sample` for the cut list of a small workshop, `--desk` for slips that could become a table, or `--ask` for a shop to ask about.
- **`fieldbook/`**: a FileMaker for now. You type a name to relate two records, and change a form where you use it.
  `racket rally-demo/old-ideas/fieldbook/fieldbook.rkt [file]`

From a checkout, compile first, or the first start takes a minute: `raco make rally-demo/old-ideas/*/*.rkt`.

**They are written in the Rally language**, `#lang rally`, where they show something. What has no window (data, formulas, rules, scripts, the programs for assistants) is plain Racket, and so is what is drawn by hand.

**What each shows of Rally**

| | Undo and steps | Commands on things | Names found in text | An assistant that proposes |
|---|---|---|---|---|
| Card file | its own, in `store.rkt` | records' menus | yes | yes |
| Cardstock | `rally/work` | yes | no | yes, for Claude Code too |
| Fieldbook | `rally/work` | yes, and proposals are runs of them | yes | yes |

`base/` has what Cardstock and Fieldbook share, without a window: things as one plain value and their file (`things.rkt`), the past of a work (`past.rkt`), two
copies brought together (`copies.rkt`), and formulas that keep their reasons (`formula.rkt`). The tests are `rally-tests/rally-demo-*-test.rkt`.

No sample calls a service. The assistants that come with them are stand-ins that count, compare or know a few sentences.

**Each file keeps what was deleted**, so that any step can be taken back. Whoever gets the file can read it. Cardstock and Fieldbook can save a copy without it.

## Fieldbook

- **A typed name makes the relation.** Type a customer's name into a repair, and the repair leads to that customer. A new name becomes a new record. The
  customer's page lists the repairs, and also the notes in which the name stands.
- **There is no mode for changing a form.** Press a field's name to see what it is, drag it to move it, and type `Deposit = Total / 2` to add one.
- **A result says how it came about**, down to the records that it uses, and says in words why one is missing.
- **The whole file can be seen as it was** after any step, and one step can be taken back alone.
- **A formula works both ways.** Type 400 where the total stands, and Fieldbook finds each single change that gives it: the hours, the rate, or the price of one part. Press
  one, or say once that the hours always give way. It works through conditions, dates and other tables. What had to be rounded is said.
- **What if.** Split the whole file in two, raise the rates in one (`Hourly rate * 1.1` for all records at once), and see both side by side, with what it comes to for each customer.
  Keep it as one step, or throw it away. What changes in the file meanwhile shows in the what-if too. What-ifs are saved with the file, but their steps are not.
- **Rules in plain words.** Type `Late if Due is before 2027-03-18 and Status is not Done` as a new field. A rule may name what other rules say, and itself: a repair is urgent if one that
  waits for it is urgent. "Why" goes down to what was typed. "What would make it so" finds the changes that would, each to be done or seen as a what-if.
  - What a rule means is Datalog, the small relative of Prolog that always comes to an end, with "not" added in stages. A rule that would go by its own opposite is refused, in words.
  - Racket's own `datalog` checks the answers in the tests, and isn't used here: it has no "not", gives no reasons, and took 26 s where this takes 0.2 s (2,000 records, one run on Linux).
- **Plan a week** (*Try, Plan a Week*): each open repair gets a day before it is due, after what it waits for, and no day is too full. It says whether it found a plan, showed that there is
  none and why, or stopped at two million steps without knowing. Each plan opens as a what-if. `plan-racklog.rkt` has the same search in Racklog, Racket's Prolog:
  the same answers in the same steps, 150 to 1,000 times slower.
- **Proposals show what they would do** before you say yes: those of the assistant, and what another copy of the file has changed differently.
- **Other programs can read and change the file.** [FORMAT.md](fieldbook/FORMAT.md) says how. What they change is a step with their name.

- **Scripts use the same commands as the menus** (*Scripts, Written*, at the right; off until you turn it on). `(help)` lists them. This one raises the rate of all open repairs:

  ```racket
  (for ([r (records "Repairs" "Status is not Done")])
    (set-value r '("Repairs" "Hourly rate") "52"))
  ```

  A script can do what the commands do and nothing else: no files, no other programs, no network. Each command in it is a step of its own. Run it in a what-if, and
  keeping that is one step.
- **A script can also be made of what you did** (*Scripts, From what was done*): pick the steps, say what is to be asked each time, and give it a name. Typing in a record counts. The script is
  kept in the file and is in the menu of what it asks for, as of each repair. What an assistant proposed and you accepted is there too.
- **An assistant of your own can come in** (*Assistant, Let an Assistant In*): for Claude Code, `claude mcp add fieldbook -- racket /full/path/to/fieldbook/let-in.rkt`. It gets the names of tables and
  fields, and the records only if you turn that on. It can ask you what a word means, and propose a field, a rule or a change. A rule that can't be read goes back to it with the reason. Even
  without the records it is told for how many of them a rule is so. What it reads goes to whoever runs it.

## Cardstock

What HyperCard did best was that using and building were one thing. That is kept, and what has changed since is added.

- **The desk is for what has no form yet.** Under *Desk*, throw slips down and write anything on them. Line three or more up, or heap them, and those that say the
  same sorts of things get a mark: "4 alike: make a table?" You see what the table would be, change its names, and make it, in one step that Undo takes back.
  Every slip becomes a card. Drop a later slip on the table and it finds its fields; drag a row off and it is a slip again.
  - It goes by where slips lie and by the dates, amounts, units and labels on them, in any order. A slip above them that says only `Boards:` names the table.
    What fits no field goes into the notes, so no word is lost. Say *Leave Them* and it asks again only when two more lie there.
  - It counts and compares, and calls no service. An assistant that is let in sees the cards, and of the slips only those that you give it.
  - It misses what a person sees at once: plain lists of names, and pairs of slips side by side. For those, choose the slips and press *Make a Table*.
    A day is read only as `2027-03-15` or `15 March 2027`, since 3/4 means two days.
  - The idea is spatial hypertext, after [VIKI](https://people.engr.tamu.edu/shipman/abstracts/chi95-abstract.html) by Shipman, Marshall and Moran (1995), which looked for structure in how people lay things out.
- **A slip can be read for what it says.** Choose slips and *Read What It Says*: an assistant that is let in may then read these slips, and proposes facts from them, such as
  *Customer: Tomas Reed*. Each stands beside the words that it came from, which are marked on the slip, and you accept, correct or refuse it by itself.
  - Cardstock checks what it can: the quoted words have to be on the slip, a text has to stand in them or be the one name here that they mean, and a day, a number or a choice has to be one.
    Whether Friday means that day is for you to see, so a value that isn't written that way is pointed out.
  - A short name is written out where it can mean only one: *Tomas* becomes *Tomas Reed*, so that a question finds the two together. The program does this, by comparing, and not the model.
  - What a slip doesn't say, the assistant is told to leave out. A card remembers which words a fact came from: *Where Is This From?*
  - Accepted facts make a new card. A slip that corrects an old card, such as a new telephone number, doesn't change that card yet.
  - Tried once on 2026-12-30 with three Claude models on 20 invented slips, with 48 facts to find, fixed beforehand: Haiku found 45 and made one up (a customer "Ines or Bea"), Sonnet and Opus
    found 47 and made none up. Haiku and Opus wrote names as short as the slips did, so none of their repairs would have
    found its customer. That is why the program now writes names out: put to it again, all 12 known customers in each model's facts are found. None obeyed a slip that gave orders to an assistant. One small trial says little about other slips.
  - The built-in helper only reads labels, such as `Customer: Ana`. Loose sentences need a real assistant.
- **A question is a card with blanks.** Under *Ask*, take a card and fill in what you know: a word, `> 100`, `< today`, `not Done`, `empty`. The cards that fit fill the
  rest, one after the other, and all of them stand in a table below. No field is the one that is asked for, so the same card finds a customer's repairs and a repair's customer.
  - A second card asks about both at once. Where two fields say the same, such as *Customer* of a repair and *Name* of a customer, they share a blank from the start;
    the chain beside a field changes that. *There is no such card* finds customers without a repair. A line above says in words what is asked.
  - Asking changes nothing. *Keep This* saves the question with the stack, and it finds what fits then.
  - It is [Query by Example](https://dblp.org/rec/conf/afips/Zloof75) (Moshe Zloof, 1975) and Prolog's pattern with blanks, without a variable to write. Underneath is plain matching
    with an index, and no Prolog or Datalog: a question has no rules in it, and Racket's `datalog` takes seconds for 3,000 cards. A test holds the two against each other.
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
