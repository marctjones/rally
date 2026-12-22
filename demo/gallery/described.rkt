#lang racket/base
;; The gallery's page of views as data: a view described by values and drawn from them, and one that a program in
;; another place describes, which can neither slow this window nor reach into it.
(require racket/contract/base racket/list racket/match racket/place racket/runtime-path racket/string
         "page.rkt" "../../element.rkt" "../../signal.rkt" "../../layout.rkt" "../../root.rkt" "../../view-data.rkt"
         "../../controls/simple.rkt" "../../controls/data-view.rkt" "../../controls/place-view.rkt" "../../elements/signal-view.rkt" "../../elements/text-field.rkt"
         "../../elements/list-view.rkt" "../../host/headless.rkt"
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
     (signal-view guest #:key 'guest #:grow 1 (lambda (p) (if p (place-view p #:grow 1) (text "Starting\u2026"))))
     (lambda ()
       (define p (dynamic-place guest-path 'main))
       (signal-set! guest p)
       (lambda () (signal-set! guest #f) (place-kill p)))))
  (row #:gap 16 #:grow 1 #:padding 4
       (column #:gap 8 #:grow 1
               (text "Described here" #:style-class 'heading)
               (data-view (signal-map describe state) #:key 'here
                          #:on-event (lambda (e) (with-transaction (signal-update! state (lambda (s) (after s e)))
                                                   (signal-set! last-event (format "~a ~s" (view-event-id e) (view-event-value e))))))
               (row #:gap 6 (text "Last event:" #:style-class 'secondary) (text last-event #:key 'event)))
       (column #:gap 8 #:grow 1
               (text "Described in another place, a program of its own" #:style-class 'heading)
               from-elsewhere)))

;; ---- what the checks find ---------------------------------------------------------------------------

(define (inside el key pred) (filter pred (element-descendants (part el key))))
(define (texts el key) (map (lambda (t) (property t 'text)) (inside el key text?)))
;; Frames until ready? holds, for ten seconds at most: the guest is another thread of the system.
(define (wait-for hl what ready?)
  (define end (+ (current-inexact-milliseconds) 10000))
  (let loop ()
    (headless-frame! hl)
    (cond [(ready?) (void)]
          [(> (current-inexact-milliseconds) end) (raise-arguments-error 'wait-for "it did not happen in ten seconds" "what" what)]
          [else (sleep 0.01) (loop)])))
(define (guest-says? el s) (member s (texts el 'guest)))
(define (guest-button el label) (findf (lambda (b) (member label (map (lambda (t) (property t 'text)) (filter text? (element-descendants b))))) (inside el 'guest button?)))

(define described
  (page 'described "Views as data" #:icon 'document #:about "Extensions show their views this way: as values, drawn by Rally. The right one runs apart from this window."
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
                  (focus! hl field) (type! hl "Call Bo")
                  (expect "the event" (said el 'event) "typed \"Call Bo\"")
                  (expect "the same field" (root-focused (headless-root hl)) field)
                  (click! hl (car (inside el 'here button?)))
                  (expect "added" (and (member "1 of 4 done. Return, or a double click, changes one." (texts el 'here)) #t) #t)
                  (expect "emptied" (text-field-value field) "")))
         (check "a list in a description reports the item by its key"
                (lambda (hl el)
                  (focus! hl (car (inside el 'here list-view?)))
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
                  (focus! hl field) (type! hl "still here")
                  (expect "typed at once" (< (- (current-inexact-milliseconds) t0) 800) #t)
                  (expect "typed" (text-field-value field) "still here")
                  (wait-for hl "the end of its work" (lambda () (guest-says? el "Worked 1 times"))))))
        #:gaps (list (gap 190 "A described toolbar cannot show a check or an icon on its actions"))))

(define described-pages (list described))
