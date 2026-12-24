#lang racket/base
;; Bold, italic and pasting as plain text in a text view whose text may be styled (rally #343), on the headless host.
(require rackunit "../rally/private/base/text-lib.rkt" "../rally/private/mechanisms/text-view-state.rkt" "../rally/private/elements/text-view.rkt" "../rally/private/tree/clipboard.rkt" "../rally/private/tree/keys.rkt"
         "../rally/private/runtime/root.rkt" "../rally/private/host/headless.rkt" "../rally/private/theme/default.rkt")

(define (show el)
  (define hl (make-headless el #:width 400 #:height 200 #:theme light-theme))
  (root-focus! (headless-root hl) el) (headless-frame! hl) hl)
(define (type! hl s) (for ([c (in-string s)]) (headless-key! hl (if (char=? c #\newline) 'enter c))))
(define (doc-string el) (editor-state-string (text-view-document el)))
(define (properties el) (property-set->list (editor-state-properties (text-view-document el))))
(define (styled-view s) (text-view (text-document s) #:styled? #t))

(test-case "bold is given to what is selected, taken back when all of it is, and undone in one step"
  (define el (styled-view "one two")) (define hl (show el))
  (text-view-select! el 0 3)
  (check-true (text-view-run! el 'bold))
  (check-equal? (properties el) '((0 3 bold #t)))
  (check-equal? (text-view-styles el) '(bold))
  (check-equal? (doc-string el) "one two")
  (text-view-select! el 0 7)
  (check-equal? (text-view-styles el) '() "a part of it is not bold")
  (text-view-run! el 'bold)
  (check-equal? (properties el) '((0 7 bold #t)))
  (text-view-run! el 'bold)
  (check-equal? (properties el) '())
  (text-view-run! el 'undo)
  (check-equal? (properties el) '((0 7 bold #t))))

(test-case "with nothing selected a style is switched for what is typed next, and typing goes on in it"
  (define heard 0)
  (define el (text-view (text-document "a ") #:styled? #t #:on-selection (lambda (from to) (set! heard (add1 heard)))))
  (define hl (show el))
  (text-view-select! el 2 2)
  (set! heard 0)
  (text-view-run! el 'bold)
  (check-equal? heard 1)
  (check-equal? (text-view-styles el) '(bold))
  (type! hl "bc")
  (check-equal? (properties el) '((2 4 bold #t)))
  (text-view-run! el 'bold)
  (type! hl "d")
  (check-equal? (doc-string el) "a bcd")
  (check-equal? (properties el) '((2 4 bold #t)))
  (text-view-run! el 'bold)
  (text-view-select! el 0 0)
  (check-equal? (text-view-styles el) '() "the caret moved, so nothing is switched"))

(test-case "a link ends where its text does, and a new line after a heading is none"
  (define el (styled-view "link")) (define hl (show el))
  (text-view-dispatch! el (make-transaction (text-view-document el) #:effects (list (effect set-property-effect '(0 4 link "https://example.org"))
                                                                                     (effect set-property-effect '(0 4 heading 1)))))
  (text-view-select! el 4 4)
  (type! hl "s\nx")
  (check-equal? (doc-string el) "links\nx")
  (check-not-false (member '(0 4 link "https://example.org") (properties el)))
  (check-not-false (member '(0 5 heading 1) (properties el))))

(test-case "a view that is not styled has no use for the commands, and types as it did"
  (define el (text-view (text-document "one"))) (define hl (show el))
  (text-view-select! el 0 3)
  (check-false (text-view-run! el 'bold))
  (check-equal? (properties el) '()))

(test-case "pasting as plain text leaves the styles of what was copied, and takes those there"
  (define el (styled-view "one two")) (define hl (show el))
  (text-view-select! el 0 3)
  (text-view-run! el 'bold)
  (text-view-run! el 'copy)
  (text-view-select! el 7 7)
  (text-view-run! el 'paste-plain)
  (check-equal? (doc-string el) "one twoone")
  (check-equal? (properties el) '((0 3 bold #t))))

(test-case "the keys of each system"
  (define (command os key . mods) (let-values ([(c _) (keymap-lookup (default-text-keymap #:os os) key mods #:os os)]) c))
  (check-equal? (command 'macosx #\b 'meta) 'bold)
  (check-equal? (command 'macosx #\b 'control) 'left)
  (check-equal? (command 'macosx #\v 'shift 'alt 'meta) 'paste-plain)
  (check-equal? (command 'windows #\i 'control) 'italic)
  (check-equal? (command 'unix #\v 'shift 'control) 'paste-plain)
  (check-equal? (command 'unix #\v 'control) 'paste))
