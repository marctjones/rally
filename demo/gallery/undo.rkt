#lang racket/base
;; The gallery's page of undo by source: one text that a person and a program both edit, each with an Undo and a Redo.
(require racket/contract/base racket/list racket/string
         "page.rkt" "../../element.rkt" "../../input.rkt" "../../layout.rkt" "../../root.rkt" "../../signal.rkt"
         (except-in "../../text-lib.rkt" text?)
         "../../controls/simple.rkt" "../../elements/text-view.rkt" "../../host/headless.rkt")
(provide (contract-out [undo-pages (listof page?)]))

(define sample "Dear Ada,\n\nWe recieve your letter, and teh parcel came to the right adress.\nPlease write when teh next one is sent.\n")
(define spellings (hash "recieve" "received" "teh" "the" "adress" "address"))

;; One history, and two queues over it: each takes the steps whose source it wants.
(define helper-queue (undo-queue 'helper (lambda (source) (eq? source 'helper))))
(define (new-document)
  (make-editor-state sample #:extensions (list (history-extension #:queues (list person-queue helper-queue)))))

;; What the helper would change in d, as changes: each misspelt word, with the right one.
(define (corrections d)
  (define s (string-of d))
  (for/list ([m (in-list (regexp-match-positions* #px"\\b(?:recieve|teh|adress)\\b" s))])
    (list (car m) (cdr m) (hash-ref spellings (substring s (car m) (cdr m))))))
(define (string-of d) (define t (editor-state-text d)) (text-ref-string t 0 (text-length t)))
;; An edit of the helper's: signed with its source, and named for its Undo.
(define (helper-edit d label changes)
  (make-transaction d #:changes changes #:annotations (list (cons source-annotation 'helper) (cons label-annotation label))))

(define (undo-view)
  (define document (signal (new-document) #:equal? eq?))
  (define view
    (text-view document #:key 'text #:name "Letter" #:grow 1 #:on-change (lambda (d tr) (signal-set! document d))))
  (define (helper! label changes-of)
    (define d (text-view-document view))
    (text-view-dispatch! view (helper-edit d label (changes-of d))))
  (define (move! transaction-of queue)
    (define tr (transaction-of (text-view-document view) #:queue queue))
    (when tr (text-view-dispatch! view tr)))
  (define (can? test queue) (signal-map (lambda (d) (test (state-history d) #:queue queue)) document))
  ;; what a queue's Undo would take back
  (define (next-step queue)
    (signal-map (lambda (d)
                  (define h (state-history d))
                  (define id (history-undo-step h #:queue queue))
                  (if id (string-append "Next to undo: " (or (history-node-label h id) "what was typed")) "Nothing to undo"))
                document))
  (define (side name queue id before)
    (row #:key id #:gap 8 #:align 'center
         (text name #:style-class 'heading #:min-width 70)
         before
         (button "Undo" #:key (list id 'undo) #:name (string-append "Undo, " name) #:enabled? (can? history-can-undo? queue)
                 #:action (lambda () (move! undo-transaction queue)))
         (button "Redo" #:key (list id 'redo) #:name (string-append "Redo, " name) #:enabled? (can? history-can-redo? queue)
                 #:action (lambda () (move! redo-transaction queue)))
         (text (next-step queue) #:key (list id 'next) #:style-class 'secondary)))
  (column #:gap 10 #:grow 1 #:padding 4
          (text "Type in the letter, let the helper work on it, and undo either one's edits in any order." #:style-class 'secondary)
          (side "You" person-queue 'you (text "Type below."))
          (side "Helper" helper-queue 'helper
                (row #:gap 8
                     (button "Correct the spelling" #:key 'correct #:enabled? (signal-map (lambda (d) (pair? (corrections d))) document)
                             #:action (lambda () (helper! "Correct the spelling" corrections)))
                     (button "Add a line" #:key 'add
                             #:action (lambda () (helper! "Add a line" (lambda (d) (define end (editor-state-length d)) (list (list end end "Added by the helper.\n"))))))))
          view))

;; ---- what the checks do -----------------------------------------------------------------------------

(define (letter el) (string-of (text-view-document (part el 'text))))
(define (type-at! hl el at s)
  (define v (part el 'text))
  (focus! hl v) (text-view-select! v at at) (type! hl s))
(define (press-on! hl el . keys) (for ([k (in-list keys)]) (click! hl (part el k))))
(define corrected (for/fold ([s sample]) ([(wrong right) (in-hash spellings)]) (string-replace s wrong right)))
(define added "Added by the helper.\n")

(define undo-page
  (page 'undo "Undo by source" #:icon 'arrow-undo #:about "You and a program edit one text, and each has an Undo that leaves the other's edits alone."
        #:view undo-view
        #:exercise (exercise "Type a letter and undo it, with a program's edits between"
                             (lambda (el r)
                               (define v (part el 'text))
                               (root-focus! r v) (text-view-select! v 0 0)
                               (lambda (i)
                                 (case (modulo i 4)
                                   [(0) (press! r #\a)]
                                   [(1) (root-focus! r (part el 'add)) (press! r 'enter) (root-focus! r v)]
                                   [(2) (press! r #\z #:mods (list (shortcut-mod)))]
                                   [else (root-focus! r (part el '(helper undo))) (press! r 'enter) (root-focus! r v)]))))
        #:checks
        (list
         (check "the Undo key takes back what you typed, and leaves what the helper did since"
                (lambda (hl el)
                  (type-at! hl el 0 "My ")
                  (press-on! hl el 'correct 'add)
                  (focus! hl (part el 'text)) (headless-key! hl #\z #:mods (list (shortcut-mod)))
                  (expect "the letter" (letter el) (string-append corrected added))
                  (headless-key! hl #\z #:mods (list (shortcut-mod)))
                  (expect "the helper's is not the key's to undo" (letter el) (string-append corrected added))))
         (check "the helper's Undo takes back a whole run of corrections, and leaves what you typed since"
                (lambda (hl el)
                  (press-on! hl el 'correct)
                  (type-at! hl el 0 "My ")
                  (press-on! hl el '(helper undo))
                  (expect "the letter" (letter el) (string-append "My " sample))
                  (press-on! hl el '(helper redo))
                  (expect "corrected again" (letter el) (string-append "My " corrected))))
         (check "undone in any order, the edits give back the letter as it was"
                (lambda (hl el)
                  (type-at! hl el 0 "My ") (press-on! hl el 'correct)
                  (type-at! hl el 3 "very ") (press-on! hl el 'add)
                  (press-on! hl el '(helper undo) '(you undo) '(helper undo))
                  (let loop () (when (element-enabled? (part el '(you undo))) (press-on! hl el '(you undo)) (loop)))
                  (expect "the letter" (letter el) sample)))
         (check "typing after the helper's edit was undone leaves its Redo"
                (lambda (hl el)
                  (press-on! hl el 'add '(helper undo))
                  (type-at! hl el 0 "My ")
                  (press-on! hl el '(helper redo))
                  (expect "the letter" (letter el) (string-append "My " sample added))))
         (check "what you undid and did again is still yours: the helper's Undo leaves it"
                (lambda (hl el)
                  (type-at! hl el 0 "My ")
                  (press-on! hl el '(you undo) 'add '(you redo))
                  (expect "both" (letter el) (string-append "My " sample added))
                  (press-on! hl el '(helper undo))
                  (expect "yours alone" (letter el) (string-append "My " sample))))
         (check "each side's buttons say whether it has something to undo, and what"
                (lambda (hl el)
                  (define (enabled) (for/list ([k '((you undo) (you redo) (helper undo) (helper redo))]) (element-enabled? (part el k))))
                  (expect "at first" (enabled) '(#f #f #f #f))
                  (press-on! hl el 'correct)
                  (expect "after the helper's edit" (enabled) '(#f #f #t #f))
                  (expect "named" (said el '(helper next)) "Next to undo: Correct the spelling")
                  (type-at! hl el 0 "x")
                  (expect "after yours" (enabled) '(#t #f #t #f))
                  (press-on! hl el '(helper undo))
                  (expect "after its undo" (enabled) '(#t #f #f #t))))
         (check "your caret stays in its place in the words when the helper edits, undoes and redoes"
                (lambda (hl el)
                  (define v (part el 'text))
                  (define (before-caret) (define-values (_ c) (text-view-selection v)) (substring (letter el) (- c 6) c))
                  (define at (cdar (regexp-match-positions #rx"Please" sample)))
                  (text-view-select! v at at)
                  (for ([k '(correct (helper undo) (helper redo))])
                    (press-on! hl el k)
                    (expect (format "after ~a" k) (before-caret) "Please")))))
        #:gaps (list (gap 204 "Undo of an older step, chosen from all of them")
                     (gap 206 "A list of the steps to undo from") (gap 205 "Undo for lists, values and dock layouts"))))

(define undo-pages (list undo-page))
