#lang racket/base
;; The gallery's page of views as data: a view described by values and drawn from them, and one that a program in
;; another place describes, which can neither slow this window nor reach into it.
(require racket/contract/base racket/list racket/match racket/place racket/runtime-path racket/string
         "page.rkt" "../../rally/element.rkt" "../../rally/main.rkt" "../../rally/grid.rkt" "../../rally/editor.rkt" "../../rally/description.rkt" (only-in "../../rally/test.rkt" headless-key! headless-root root-focus! root-focused)
         (for-syntax racket/base))
(provide (contract-out [described-pages (listof page?)]))

(define-runtime-path guest-path "guest.rkt")

;; The state, and the view it is described by. An event gives the next state; nothing here is an element.
(struct tasks (draft all done) #:transparent)   ; done: the tasks that are
(define start (tasks "" '("Write the plan" "Ask Ada" "Book the room") '("Ask Ada")))
(define (describe s)
  (match-define (tasks draft all done) s)
  (column/data #:gap 8
    (row/data #:gap 6
              (field/data draft #:key 'draft #:label "New task" #:on-change 'typed)
              (button/data "Add" #:key 'add #:action 'add #:enabled? (not (string=? (string-trim draft) ""))))
    (list/data (for/list ([t (in-list all)]) (item t t #:icon (if (member t done) 'checkmark-circle 'edit) #:detail (and (member t done) "Done")))
               #:key 'tasks #:name "Tasks" #:min-height 130 #:on-activate 'toggled)
    (text/data (format "~a of ~a done. Return, or a double click, changes one." (length done) (length all)) #:key 'count)))
(define (after s e)
  (match-define (tasks draft all done) s)
  (match e
    [(view-event 'typed _ text) (struct-copy tasks s [draft text])]
    [(view-event 'add _ _) (tasks "" (if (member draft all) all (append all (list draft))) done)]
    [(view-event 'toggled _ t) (struct-copy tasks s [done (if (member t done) (remove t done) (cons t done))])]
    [_ s]))

(define (described-view)
  (define state (signal start))
  (define last-event (signal "Nothing yet"))
  ;; the guest runs while the page is shown
  (define guest (signal #f #:equal? eq?))
  (define from-elsewhere
    (while-attached!
     (signal-view guest #:key 'guest #:grow 1 (lambda (p) (if p
                                                                       ;; the program's own key, wherever the focus is in there
                                                                       (place-view p #:grow 1 #:kept-keys '(f9)
                                                                                   #:keys (hash 'f9 (lambda () (signal-set! last-event "F9, which the guest never gets"))))
                                                                       (text "Starting\u2026"))))
     (lambda ()
       (define p (dynamic-place guest-path 'main))
       (signal-set! guest p)
       (lambda () (signal-set! guest #f) (place-kill p)))))
  (row #:gap 16 #:grow 1 #:padding 4
       (column #:gap 8 #:grow 1
               (text "Described here" #:style-class 'heading)
               (description-view (signal-map describe state) #:key 'here
                          #:on-event (lambda (e) (with-transaction (signal-update! state (lambda (s) (after s e)))
                                                   (signal-set! last-event (format "~a ~s" (view-event-id e) (view-event-value e))))))
               (row #:gap 6 (text "Last event:" #:style-class 'secondary) (text last-event #:key 'event)))
       (column #:gap 8 #:grow 1
               (text "Described in another place, a program of its own" #:style-class 'heading)
               from-elsewhere)))

;; ---- what the checks find ---------------------------------------------------------------------------

(define (inside el key pred) (filter pred (element-descendants (part el key))))
(define (texts el key) (map (lambda (t) (property t 'text)) (inside el key text?)))
(define (guest-says? el s) (member s (texts el 'guest)))
(define (guest-button el label) (findf (lambda (b) (member label (map (lambda (t) (property t 'text)) (filter text? (element-descendants b))))) (inside el 'guest button?)))

(define described
  (page 'described "Views as data" #:icon 'document #:about "Extensions show their views this way: as values, drawn by Rally. The right one runs apart from this window, and has an editor with a table, a sheet of 100,000 rows, and one Undo for both."
        #:view described-view
        #:exercise (exercise "Type a letter, which describes the view anew"
                             (lambda (el r)
                               (root-focus! r (car (inside el 'here text-field?)))
                               (lambda (i) (press! r (if (= 9 (modulo i 10)) 'backspace #\a)))))
        #:checks
        (list
         (check "events come back as data, and the next description keeps the field and its focus"
                (lambda (hl el)
                  (define field (car (inside el 'here text-field?)))
                  (focus-on! hl field) (type! hl "Call Bo")
                  (expect "the event" (said el 'event) "typed \"Call Bo\"")
                  (expect "the same field" (root-focused (headless-root hl)) field)
                  (click! hl (car (inside el 'here button?)))
                  (expect "added" (and (member "1 of 4 done. Return, or a double click, changes one." (texts el 'here)) #t) #t)
                  (expect "emptied" (text-field-value field) "")))
         (check "a list in a description reports the item by its key"
                (lambda (hl el)
                  (focus-on! hl (car (inside el 'here list-view?)))
                  (headless-key! hl 'home) (headless-key! hl 'enter)
                  (expect "the event" (said el 'event) "toggled \"Write the plan\"")))
         (check "a view from another place arrives, and answers"
                (lambda (hl el)
                  (wait-for hl "the first view" (lambda () (guest-says? el "Pressed 0 times")))
                  (click! hl (guest-button el "Press"))
                  (wait-for hl "the answer" (lambda () (guest-says? el "Pressed 1 times")))))
         (check "while the other place is busy for a second, this window is not"
                (lambda (hl el)
                  (wait-for hl "the first view" (lambda () (guest-says? el "Pressed 0 times")))
                  (click! hl (guest-button el "Work for a second"))
                  (define t0 (current-inexact-milliseconds))
                  (define field (car (inside el 'here text-field?)))
                  (focus-on! hl field) (type! hl "still here")
                  (expect "typed at once" (< (- (current-inexact-milliseconds) t0) 800) #t)
                  (expect "typed" (text-field-value field) "still here")
                  (wait-for hl "the end of its work" (lambda () (guest-says? el "Worked 1 times")))))
         (check "what is typed in the guest's editor while the guest is busy is all there, and reaches it"
                (lambda (hl el)
                  (wait-for hl "the first view" (lambda () (pair? (inside el 'guest text-view?))))
                  (define editor (car (inside el 'guest text-view?)))
                  (define (text-now) (rope->string (editor-state-text (text-view-document editor))))
                  (define before (text-now))
                  (click! hl (guest-button el "Work for a second"))
                  (focus-on! hl editor) (headless-key! hl 'home)
                  (type! hl "one two ")
                  (define after (text-now))
                  (expect "typed at once" (string-length after) (+ (string-length before) 8))
                  (wait-for hl "the guest's count" (lambda () (guest-says? el (format "~a characters here" (string-length after)))))
                  (expect "the text after its answers" (text-now) after)))
         (check "the guest's sheet has the cells that are in view, and a total follows an edit"
                (lambda (hl el)
                  (wait-for hl "the first view" (lambda () (pair? (inside el 'guest grid-view?))))
                  (define grid (car (inside el 'guest grid-view?)))
                  (define (cell r c) (grid-source-cell (property grid 'source) r c))
                  (wait-for hl "the first cells" (lambda () (equal? (cell 0 3) "2")))
                  (grid-view-scroll-to! grid 99999 0)
                  (wait-for hl "the last cells" (lambda () (equal? (cell 99999 0) "Item 100000")))
                  (grid-view-select! grid '(cell 0 1)) (focus-on! hl grid)
                  (type! hl "50") (headless-key! hl 'enter)
                  (expect "the edit, at once" (cell 0 1) "50")
                  (wait-for hl "the total" (lambda () (equal? (cell 0 3) "100")))))
         (check "a key that the window keeps is not the guest's"
                (lambda (hl el)
                  (wait-for hl "the first view" (lambda () (pair? (inside el 'guest text-view?))))
                  (focus-on! hl (car (inside el 'guest text-view?)))
                  (headless-key! hl 'f9)
                  (expect "the window's" (said el 'event) "F9, which the guest never gets")))
         (check "bold and tables are in the guest's text, and its history is one of the notes and the sheet"
                (lambda (hl el)
                  (wait-for hl "the first view" (lambda () (pair? (inside el 'guest text-view?))))
                  (define editor (car (inside el 'guest text-view?)))
                  (define grid (car (inside el 'guest grid-view?)))
                  (define (cell r c) (grid-source-cell (property grid 'source) r c))
                  (define (rich) (state-rich-text (text-view-document editor)))
                  (define (bold-at i) (hash-ref (property-set-at (rich-text-properties (rich)) i) 'bold #f))
                  (define before (editor-state-length (text-view-document editor)))
                  (expect "a table" (length (text-table-rows (text-table-at (rich) (- before 5)))) 2)
                  (focus-on! hl editor)
                  (text-view-select! editor 5 9) (text-view-run! editor 'bold)
                  (expect "bold at once" (bold-at 6) #t)
                  (wait-for hl "the first cells" (lambda () (equal? (cell 0 3) "2")))
                  (grid-view-select! grid '(cell 0 1)) (focus-on! hl grid)
                  (type! hl "9") (headless-key! hl 'enter)
                  (wait-for hl "the total" (lambda () (equal? (cell 0 3) "18")))
                  (focus-on! hl editor)
                  (text-view-run! editor 'undo)
                  (wait-for hl "the sheet as it was" (lambda () (equal? (cell 0 3) "2")))
                  (expect "still bold" (bold-at 6) #t)
                  (text-view-run! editor 'undo)
                  (wait-for hl "the words as they were" (lambda () (not (bold-at 6))))))
         (check "in the guest's sheet a row is added and a column moved"
                (lambda (hl el)
                  (wait-for hl "the first view" (lambda () (pair? (inside el 'guest grid-view?))))
                  (define grid (car (inside el 'guest grid-view?)))
                  (define (source) (property grid 'source))
                  (grid-view-scroll-to! grid 100000 0)
                  (grid-view-select! grid '(cell 100000 0)) (focus-on! hl grid)
                  (type! hl "Tea") (headless-key! hl 'enter)
                  (expect "a row more, at once" (list (grid-source-rows (source)) (grid-source-cell (source) 100000 0)) '(100001 "Tea"))
                  (wait-for hl "its total from the guest" (lambda () (equal? (grid-source-cell (source) 100000 3) "0")))
                  ((property grid 'on-column-move) 0 0 2)
                  (wait-for hl "the names in another order" (lambda () (equal? (grid-source-column-label (source) 1) "Item")))
                  (grid-view-scroll-to! grid 0 0)
                  (wait-for hl "and the cells" (lambda () (equal? (grid-source-cell (source) 0 1) "Item 1")))
                  (expect "a merged cell with them" (grid-source-merged-at (source) 6 1) (grid-range 5 1 6 1)))))))

(define described-pages (list described))
