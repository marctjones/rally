#lang racket/base
;; The gallery's page of rally-kit's history controls (rally #206, #362): a letter that a person and a program both edit.
(require racket/contract/base racket/list
         "example.rkt" "example-tabs.rkt" "page.rkt" "../../rally/main.rkt" "../../rally/editor.rkt" "../../rally/element.rkt" "../../rally-kit/main.rkt" "../controls/history-slider.rkt"
         (only-in "../../rally/test.rkt" headless-frame! headless-key!))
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

(define then-and-now
  (example
   (define (edit s who label find new)
     (define at (car (regexp-match-positions find (editor-state-string s))))
     (state-dispatch s (make-transaction s #:changes (list (list (car at) (cdr at) new))
                                         #:annotations (list (cons source-annotation who) (cons label-annotation label)))))
   (define document
     (signal
      (for/fold ([s (text-document "" #:extensions (list (history-extension #:queues (list (undo-queue 'all (lambda (who) #t))))))])
                ([e (list (list 'person "Write the letter" #rx"^" "Dear Ada,\nTeh parcel came.\n") (list "Helper" "Correct the spelling" #rx"Teh" "The")
                          (list "Ben" "Say how large" #rx"parcel" "large parcel") (list 'person "Sign it" #rx"$" "Yours, Mary\n"))])
        (apply edit s e))
      #:equal? eq?))
   (define then (signal #f))     ; a moment, or #f for the present
   (column #:gap 10 #:grow 1
           (history-slider document #:key 'slider #:on-show (lambda (m) (signal-set! then m)))
           (text-view (signal-map (lambda (d m) (if m (history-moment-value m) d)) document then) #:key 'letter #:name "Letter" #:grow 1
                      #:read-only? (signal-map history-moment? then)
                      #:overlay (signal-map (lambda (m) (and m (history-moment-back m) (mark-places (change-places (history-moment-back m))))) then)
                      #:on-change (lambda (d _tr) (signal-set! document d))))))

(define entries
  (list (list 'changes-list "History list" "Choose a change: the text shows what Undo would take away, and the button counts the changes that go." changes-list)
        (list 'then-and-now "History slider" "An example to copy: rally-demo/controls/history-slider.rkt. Drag back through the changes: the letter as it was then, what was done to it, and who did it." then-and-now)))
(define (show! hl el id) (show-example! hl el entries id))
(define (string-in x) (editor-state-string (text-view-document (part x 'letter))))

(define history-page
  (page 'kit-history "Kit: history" #:icon 'arrow-undo
        #:about "The changes to a letter, who made each, a button that undoes any of them and a slider back through them, from rally-kit, with their code."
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
         (check "the slider shows the letter as it was, and the present again"
                (lambda (hl el)
                  (define x (show! hl el 'then-and-now))
                  (define now (string-in x))
                  (focus-on! hl (findf slider? (element-descendants (part x 'slider))))
                  (for ([_ (in-range 3)]) (headless-key! hl 'left)) (headless-frame! hl)
                  (expect "after the first change" (string-in x) "Dear Ada,\nTeh parcel came.\n")
                  (headless-key! hl 'left) (headless-frame! hl) (expect "the start" (string-in x) "")
                  (for ([_ (in-range 4)]) (headless-key! hl 'right)) (headless-frame! hl)
                  (expect "the present" (string-in x) now)))
         (example-code-check entries))))

(define kit-history-pages (list history-page))
