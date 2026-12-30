#lang racket/base
;; Work: a program's value with its steps (docs/DESIGN.md section 11), and the earlier copies of a file that saves itself
(void (putenv "RALLY_HOST" "headless"))
(require "temp.rkt" rackunit racket/file racket/list "../rally/main.rkt" "../rally/work.rkt" (only-in "../rally/element.rkt" action-enabled-now?) "../rally/platform/earlier-copies.rkt")

(define start (hash 'title "Lease" 'open? #t 'notes (hash 1 "a" 2 "b")))
(define ((put k v) h) (hash-set h k v))
(define ((note n s) h) (hash-set h 'notes (hash-set (hash-ref h 'notes) n s)))
(define helper (call-as-author (author 'script "Helper") current-author))
(define labels (lambda (w) (map work-step-label (work-steps w))))
(define (why r) (and (off-because? r) (off-because-why r)))

(test-case "a change is a step, and one that changes nothing is none"
  (define w (work start))
  (define a (work-change w "Close" (put 'open? #f)))
  (check-equal? (hash-ref (work-value a) 'open?) #f)
  (check-equal? (labels a) '("Close"))
  (check-equal? (work-step-author (first (work-steps a))) 'person)
  (check-eq? (work-change a "Close" (put 'open? #f)) a)
  (check-equal? (work-value (work-undo a)) start)
  (check-equal? (work-value (work-redo (work-undo a))) (work-value a))
  (check-equal? (why (work-undo w)) "Nothing to undo")
  (check-equal? (why (work-redo a)) "Nothing to redo"))
(test-case "changes of one group and one author are one step, until a pause"
  (define (type w s) (work-change w "Edit title" (put 'title s) #:group 'title))
  (define w (type (type (work start) "L") "Le"))
  (check-equal? (labels w) '("Edit title"))
  (check-equal? (work-value (work-undo w)) start)
  (check-equal? (length (work-steps (type (work-pause w) "Lea"))) 2)
  (check-equal? (work-steps (type w "Lease")) '() "typed and taken out again: no step")
  (check-equal? (work-value (work-undo (type (type w "Lease") "Lea"))) start)
  (define other (work-change w "Edit title" (put 'title "X") #:group 'title #:author helper))
  (check-equal? (length (work-steps other)) 2)
  (check-equal? (hash-ref (work-value (work-undo (type other "Y"))) 'title) "X"))
(test-case "steps that changed different keys are taken back in any order, also in a hash within"
  (define w (work-change (work-change (work-change (work start) "Close" (put 'open? #f)) "Note 1" (note 1 "A")) "Note 2" (note 2 "B")))
  (define ids (map work-step-id (work-steps w)))
  (define w2 (work-take-back w (second ids)))
  (check-equal? (work-value w2) (hash 'title "Lease" 'open? #f 'notes (hash 1 "a" 2 "B")))
  (check-equal? (labels w2) '("Note 2" "Close"))
  (check-equal? (why (work-take-back w2 (second ids))) "This was taken back already")
  (check-equal? (work-value (work-redo w2)) (work-value w))
  (define w3 (work-take-back w2 (third ids)))
  (check-equal? (work-value (work-undo w3)) start "Undo goes on with what is left"))
(test-case "what a later step was built on stays, and it says so"
  (define w (work-change (work-change (work start) "Rename" (put 'title "L1")) "Rename again" (put 'title "L2") #:author helper))
  (define id (work-step-id (second (work-steps w))))
  (check-equal? (why (work-take-back w id)) "Something later was built on it: Rename again, by Helper")
  (check-equal? (work-value (work-take-back w id #:dependents 'with)) start))
(test-case "a list is compared by position, and a struct as a whole"
  (struct matter (name) #:transparent)
  (define w (work-change (work-change (work (map matter '("a" "b" "c"))) "First" (lambda (l) (cons (matter "A") (cdr l)))) "Last" (lambda (l) (list-set l 2 (matter "C")))))
  (check-equal? (work-value (work-take-back w (work-step-id (second (work-steps w))))) (map matter '("a" "b" "C")))
  (define whole (work-change (work-change (work (matter "a")) "One" (lambda (_) (matter "b"))) "Two" (lambda (_) (matter "c"))))
  (check-true (off-because? (work-take-back whole (work-step-id (second (work-steps whole))))))
  (check-equal? (work-value (work-undo (work-undo whole))) (matter "a")))
(test-case "whose steps Undo takes back is one setting"
  (define (both w) (work-change (work-change w "Mine" (put 'title "M")) "Helper's" (put 'open? #f) #:author helper))
  (check-equal? (labels (work-undo (both (work start)))) '("Mine"))
  (define own (both (work start #:undo-wants (lambda (a) (eq? a 'person)))))
  (check-equal? (labels own) '("Helper's" "Mine") "all are listed")
  (define undone (work-undo own))
  (check-equal? (work-value undone) (hash-set start 'open? #f))
  (check-equal? (why (work-undo undone)) "Nothing to undo")
  (check-equal? (work-value (work-redo undone)) (work-value own)))
(test-case "a step of another's in the way is named, where the value is one whole"
  (define w (work-change (work-change (work 1 #:undo-wants (lambda (a) (eq? a 'person))) "Two" (lambda (_) 2)) "Three" (lambda (_) 3) #:author helper))
  (check-equal? (why (work-undo w)) "Something later was built on it: Three, by Helper"))
(test-case "and where it set the same key"
  (define w (work-change (work-change (work start #:undo-wants (lambda (a) (eq? a 'person))) "Mine" (put 'title "M")) "Helper's" (put 'title "H") #:author helper))
  (check-equal? (why (work-undo w)) "Something later was built on it: Helper's, by Helper"))
(test-case "the author is who asked"
  (define w (call-as-author helper (lambda () (work-change (work start) "Close" (put 'open? #f)))))
  (check-equal? (work-step-author (first (work-steps w))) helper))
(test-case "a value that would not hold together is refused with the program's reason"
  ;; note 1 names a person who must be there
  (define (check v) (and (equal? (hash-ref v 'about #f) "Ada") (not (hash-ref v "Ada" #f)) "Ada is still named"))
  (define w (work-change (work-change (work (hash) #:check check) "Add Ada" (put "Ada" #t)) "Write" (put 'about "Ada")))
  (check-equal? (why (work-take-back w (work-step-id (second (work-steps w))))) "Ada is still named")
  (check-equal? (work-value (work-undo (work-undo w))) (hash)))
(test-case "another file: nothing of the old one is left"
  (define w (work-restart (work-change (work start) "Close" (put 'open? #f)) (hash)))
  (check-equal? (work-value w) (hash)) (check-equal? (work-steps w) '()) (check-true (off-because? (work-undo w))))
(test-case "the differences are for a store of the program's own, forth and back"
  (define w (work-change (work start) "Several" (lambda (h) ((note 2 "B") (hash-remove ((put 'new 1) h) 'title)))))
  (define (sorted l) (sort l string<? #:key (lambda (d) (format "~a" (cadr d)))))
  (check-equal? (sorted (work-differences start (work-value w))) '((add (new) 1) (change (notes 2) "b" "B") (remove (title) "Lease")))
  (check-equal? (sorted (work-differences (work-value w) (work-value (work-undo w)))) '((remove (new) 1) (change (notes 2) "B" "b") (add (title) "Lease")))
  (check-equal? (work-differences 1 1) '()))
(test-case "the actions follow the work, and say why they are off"
  (define state (signal (work start)))
  (define undo (work-undo-action state)) (define redo (work-redo-action state))
  (check-equal? (off-because-why (action-off-because undo)) "Nothing to undo")
  (signal-update! state (lambda (w) (work-change w "Close" (put 'open? #f))))
  (check-true (action-enabled-now? undo))
  (undo)
  (check-equal? (work-value (signal-peek state)) start)
  (redo)
  (check-equal? (labels (signal-peek state)) '("Close")))

(test-case "earlier copies: the newest of each minute, hour, day and month stay"
  (define dir (make-temporary-directory))
  (define file (build-path dir "Matters.json")) (define folder (build-path dir "Earlier"))
  (define (save! s now) (display-to-file s file #:exists 'truncate) (keep-earlier-copy! folder file #:now now))
  (define t0 (* 86400 20000))
  (check-equal? (earlier-copies folder) '())
  (for ([i 200]) (save! i (+ t0 (* i 30))))                 ; twice a minute, for 100 minutes
  (define now (+ t0 (* 199 30)))
  (define cs (earlier-copies folder))
  (check-equal? (file->string (earlier-copy-file (first cs))) "199")
  (check-true (<= 60 (length cs) 63) (format "~a" (length cs)))
  (save! "next day" (+ now 90000))
  (check-true (<= (length (earlier-copies folder)) 3))
  (save! "next year" (+ now (* 400 86400)))
  (check-equal? (map (lambda (c) (file->string (earlier-copy-file c))) (earlier-copies folder)) '("next year" "next day")))

;; ---- the steps as data ------------------------------------------------------------------------------

(require json racket/port racket/string)
(define (through-json d) (string->jsexpr (jsexpr->string d)))
(define (through-write d) (with-input-from-string (with-output-to-string (lambda () (write d))) read))
(define (told w) (map (lambda (s) (list (work-step-label s) (work-step-author s) (work-step-time s))) (work-steps w)))
(test-case "the steps go through a file, as JSON or as written, and Undo goes on"
  (define w (for/fold ([w (work start)]) ([i 5]) (work-change w (format "Step ~a" i) (lambda (h) ((note i 'x) (hash-set (hash-remove h 'title) 'list (list i 1/2 2.5 #t))))  #:author (if (odd? i) helper 'person))))
  (for ([through (list through-json through-write)])
    (define again (work-restart (work #f) (work-value w) #:steps (through (work->steps-data w))))
    (check-equal? (told again) (told w))
    (define-values (all none-left) (for/fold ([a w] [b again]) ([_ 5]) (check-equal? (work-value a) (work-value b)) (values (work-undo a) (work-undo b))))
    (check-equal? (work-value none-left) start)))
(test-case "a list and a whole value go through too, and a struct with the program's help"
  (struct matter (name) #:transparent)
  (define w (work-change (work-change (work (map matter '("a" "b"))) "Add" (lambda (l) (append l (list (matter "c"))))) "Drop" cdr))
  (check-exn #rx"#:value->data" (lambda () (work->steps-data w)))
  (define again (work-restart (work #f) (work-value w) #:steps (through-json (work->steps-data w #:value->data matter-name)) #:data->value matter))
  (check-equal? (work-value (work-undo again)) (map matter '("a" "b" "c")))
  (check-equal? (work-value (work-undo (work-undo again))) (map matter '("a" "b")))
  (define whole (work-change (work 1) "Two" add1))
  (check-equal? (work-value (work-undo (work-restart (work 0) 2 #:steps (work->steps-data whole)))) 1))
(test-case "what was taken back is not in the data, also one from the middle"
  (define w (work-change (work-change (work-change (work start) "Secret" (put 'secret "hidden words")) "Close" (put 'open? #f)) "Rename" (put 'title "L")))
  (define w2 (work-take-back w (work-step-id (last (work-steps w)))))
  (check-false (string-contains? (format "~s" (work->steps-data w2)) "hidden"))
  (check-equal? (labels (work-restart (work #f) (work-value w2) #:steps (work->steps-data w2))) '("Rename" "Close"))
  (check-true (string-contains? (format "~s" (work->steps-data (work-change w "Delete" (lambda (h) (hash-remove h 'secret))))) "hidden") "what was deleted is, so they are left out unless asked for")
  (define plain (work-forget-steps w))
  (check-equal? (work-value plain) (work-value w)) (check-equal? (work->steps-data plain) '()))
(test-case "steps that are damaged, or of another value, are left out"
  (define w (work-change (work-change (work start) "Close" (put 'open? #f)) "Rename" (put 'title "L")))
  (define data (work->steps-data w))
  (define (kept v d) (length (work-steps (work-restart (work #f) v #:steps d))))
  (check-equal? (kept (work-value w) data) 2)
  (check-equal? (kept (hash-set (work-value w) 'title "changed elsewhere") data) 0)
  (for ([bad (list "x" '(1) '(("a" "b" 1)) (list (list "l" '("symbol" "person") -1 '("keys"))) '(("l" ("author" "king" "x") 1 ("whole" 1 2))) (cons (car data) data))])
    (check-equal? (kept (work-value w) bad) 0 (format "~s" bad))))
(test-case "however steps were taken back and done again, the data hold those that stand, and going through them gives the start"
  (for ([seed 60])
    (random-seed seed)
    (define w
      (for/fold ([w (work start)]) ([i 25])
        (define r
          (case (random 6)
            [(0) (work-undo w)] [(1) (work-redo w)]
            [(2) (let ([s (work-steps w)]) (if (pair? s) (work-take-back w (work-step-id (list-ref s (random (length s))))) w))]
            [else (work-change w (format "Step ~a" i) (put (random 4) i) #:author (if (zero? (random 2)) helper 'person))]))
        (if (work? r) r w)))
    (define again (work-restart (work #f) (work-value w) #:steps (work->steps-data w)))
    (check-true (and (member (told again) (list (told w) (filter (lambda (t) (member t (told again))) (told w)))) #t) (format "seed ~a" seed))
    (define first-value (for/fold ([a again]) ([_ (work-steps again)]) (work-undo a)))
    (check-equal? (work-value first-value) start (format "seed ~a" seed))))
