#lang racket/base
;; What the Cocoa host asks of an open or save panel, and what it makes of the answer (host/cocoa/file-panel.rkt), with
;; no panel: a real one is a window full of the person's files (#309).
(require rackunit "../rally/private/host/cocoa/file-panel.rkt")

(define notes '(("Text" ("*.md" "*.txt")) ("Markdown" ("*.md"))))

(test-case "an open panel chooses files, of the filters' types"
  (check-equal? (make-panel-request 'open "Pick a note" "/notes" "ignored.md" notes #t)
                (panel-request #f #t #f #t '("md" "txt") #f "Pick a note" "/notes" #f))
  (check-false (panel-request-multiple? (make-panel-request 'open #f #f #f '() #f)))
  (check-false (panel-request-message (make-panel-request 'open "" #f #f '() #f)) "no empty line above the files"))

(test-case "a folder panel chooses one folder, whatever was asked for"
  (check-equal? (make-panel-request 'folder #f #f #f '() #t) (panel-request #f #f #t #f '() #f #f #f #f)))

(test-case "a save panel offers a name"
  (check-equal? (make-panel-request 'save #f #f "note.md" '(("Markdown" ("*.md"))) #f)
                (panel-request #t #f #f #f '("md") #f #f #f "note.md")))

(test-case "a panel's file types come from the filters' *.ext globs"
  (define (types filters) (call-with-values (lambda () (filter-extensions filters)) list))
  (check-equal? (types '(("Text" ("*.md" "*.txt")) ("All" ("*.*")))) '(("md" "txt") #t))
  (check-equal? (types '(("Notes" ("note-*.md")))) '(() #f))
  (check-equal? (types '()) '(() #f)))

(test-case "the answer is what was named, and #f when it was cancelled or names nothing"
  (check-equal? (panel-answer 1 (lambda () '("/a" "/b"))) '("/a" "/b"))
  (check-equal? (panel-answer 1 (lambda () '(#f "/b"))) '("/b"))
  (check-false (panel-answer 1 (lambda () '(#f))))
  (check-false (panel-answer 0 (lambda () (error "a cancelled panel is not asked for files")))))
