#lang racket/base
;; The gallery's page of rally-kit's history controls (rally #206, #362): a letter that a person and a program both edit.
(require racket/contract/base racket/list
         "example.rkt" "example-tabs.rkt" "page.rkt" "../../main.rkt" "../../editor.rkt" "../../element.rkt" "../../rally-kit/main.rkt"
         (only-in "../../test.rkt" headless-frame!))
(provide (contract-out [kit-history-pages (listof page?)]))

(define changes-list
  (example
   (define helper (undo-queue 'helper (lambda (source) (equal? source "Helper"))))
   (define document
     (signal (text-document "Dear Ada,\nThe parcel came.\n" #:extensions (list (history-extension #:queues (list person-queue helper))))
             #:equal? eq?))
   (define chosen (signal #f))
   (define letter
     (text-view document #:key 'letter #:name "Letter" #:grow 1 #:overlay (history-marks document chosen)
                #:on-change (lambda (d _tr) (signal-set! document d))))
   (define (edit! label find new)
     (define d (signal-peek document))
     (define at (regexp-match-positions find (editor-state-string d)))
     (when at
       (text-view-dispatch! letter
                            (make-transaction d #:changes (list (list (caar at) (cdar at) new))
                                              #:annotations (list (cons source-annotation "Helper") (cons label-annotation label))))))
   (define (undo! step)
     (define tr (undo-at-transaction (signal-peek document) step #:dependents 'with))
     (when tr (text-view-dispatch! letter tr)))
   (column #:gap 10 #:grow 1
           (row #:gap 8
                (button "Let the helper add a word" #:key 'word #:action (lambda () (edit! "Add a word" #rx"(?=parcel)" "large ")))
                (button "Let it change that word" #:key 'more #:action (lambda () (edit! "Change the word" #rx"large" "small"))))
           (row #:gap 12 #:grow 1
                letter
                (history-list document #:key 'list #:width 340 #:chosen chosen
                              #:on-choose (lambda (step) (signal-set! chosen step)) #:on-undo undo!)))))

(define entries
  (list (list 'changes-list "History list" "Choose a change: the text shows what Undo would take away, and the button counts the changes that go." changes-list)))
(define (show! hl el id) (show-example! hl el entries id))
(define (string-in x) (editor-state-string (text-view-document (part x 'letter))))

(define history-page
  (page 'kit-history "Kit: history" #:icon 'arrow-undo
        #:about "The changes to a letter, who made each, and a button that undoes any of them, from rally-kit, with their code."
        #:view (lambda () (example-tabs entries))
        #:exercise example-exercise
        #:checks
        (list
         (check "an older change is undone with the one that builds on it, and the button says so"
                (lambda (hl el)
                  (define x (show! hl el 'changes-list))
                  (define changes (part x 'list))
                  (define (undo) (last (filter button? (element-descendants changes))))
                  (define rows (findf list-view? (element-descendants changes)))
                  (define before (string-in x))
                  (expect "nothing chosen" (element-enabled? (undo)) #f)
                  (click! hl (part x 'word)) (click! hl (part x 'more)) (headless-frame! hl)
                  (list-view-select! rows 1) (headless-frame! hl)
                  (expect "counted" (button-text (undo)) "Undo 2 Changes")
                  (click! hl (undo)) (headless-frame! hl)
                  (expect "the letter" (string-in x) before)
                  (expect "it is undone" (element-enabled? (undo)) #f)))
         (example-code-check entries))))

(define kit-history-pages (list history-page))
