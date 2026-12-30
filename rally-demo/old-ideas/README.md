# Demos of old ideas

Sample programs that try ideas of older systems on Rally. They are no part of the toolkit, and what they hold in common is in `base/`.

- **`card-file/`**: cards as in HyperCard, lines that file themselves as in Lotus Agenda, and links that both ends know.
  `racket rally-demo/old-ideas/card-file/card-file.rkt [file]`. Without a file it opens a sample; all names in it are invented.
- **`base/`**: things with an identity, facts that are proposed or confirmed, and steps with authors, as one immutable value; its file; and putting two copies together. No window.
- **`rules/`**: rules over confirmed facts with Racket's Datalog, and the reasons for each answer.

From a checkout, compile first, or the first start takes a minute: `raco make rally-demo/old-ideas/card-file/card-file.rkt rally-demo/old-ideas/card-file/helper.rkt`.

Tests: `raco test rally-demo/old-ideas/base rally-demo/old-ideas/card-file/card-file-test.rkt rally-demo/old-ideas/card-file/window-test.rkt`. They need no screen.
