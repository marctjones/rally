#lang racket/base
;; TRIAL. racket -l- raco test objects-trial/objects-test.rkt
(require rackunit racket/list "office.rkt" "kinds.rkt" "../rally/main.rkt" "../rally/editor.rkt" "../rally/test.rkt" "../rally/draw.rkt" (only-in "../rally/element.rkt" root-overlays)
         "../rally/private/runtime/shown-objects.rkt")
(define (open)
  (define o (make-office)) (define h (make-headless (office-view o) #:width 620 #:height 640 #:theme light-theme))
  (office-attach! o (headless-root h)) (headless-frame! h)
  (values o h (headless-root h)))
(define (places r name) (filter (lambda (s) (equal? (shown-name s) name)) (shown-objects r values)))
(define (middle s) (let ([b (shown-bounds s)]) (values (+ (rect-x b) (/ (rect-w b) 2)) (+ (rect-y b) (/ (rect-h b) 2)))))
(define (nodes h) (append-map accessibility-nodes (root-overlays (headless-root h))))
(define (named ns title) (for/or ([n (in-list ns)]) (if (equal? (accessibility-node-name n) title) n (named (accessibility-node-children n) title))))
(define (titles ns) (append* (for/list ([n (in-list ns)]) (append (if (memq (accessibility-node-role n) '(menu-item list-box-option)) (list (accessibility-node-name n)) '()) (titles (accessibility-node-children n))))))
(define (press! h n) (define b (accessibility-node-bounds n)) (headless-click! h (+ (rect-x b) 20) (+ (rect-y b) (/ (rect-h b) 2))))
(define (right! h s) (define-values (x y) (middle s)) (headless-right-click! h x y))
(define (choose! h title) (press! h (named (nodes h) title)))
(define (by o name) (findf (lambda (v) (equal? (name-of v) name)) (hash-values (signal-peek (office-db o)))))
(define (lawyer-of o name) (matter-lawyer (by o name)))

(test-case "one value is found wherever it shows: a grid, a text and a drawing"
  (define-values (o h r) (open))
  (check-equal? (length (places r "Ben Okafor")) 4) (check-equal? (length (places r "License audit")) 3)
  (check-true (for/and ([s (places r "Ben Okafor")]) (eq? (shown-value s) (by o "Ben Okafor")))))
(test-case "the menu has what the program can do with that kind of thing, in all three"
  (for ([i 3]) (define-values (o h r) (open)) (right! h (list-ref (places r "License audit") i))
    (check-equal? (take (titles (nodes h)) 2) '("Hand over\u2026" "Close")))
  (define-values (o h r) (open)) (right! h (first (places r "Tern Robotics")))
  (check-equal? (titles (nodes h)) '("Write a letter" "Make an invoice" "Send statement"))   ; a client is a person
  (define-values (o2 h2 r2) (open)) (right! h2 (last (places r2 "Ada Birch")))
  (check-equal? (titles (nodes h2)) '("Write a letter" "Move all matters\u2026" "Change details")))
(define (ask-hand-over!) (define-values (o h r) (open)) (right! h (first (places r "License audit"))) (choose! h "Hand over\u2026") (values o h r))
(test-case "a command asks, and takes a value pointed at in any of them"
  (for ([i 4]) (define-values (o h r) (ask-hand-over!))
    (check-true (asking? r))
    (define-values (x y) (middle (list-ref (places r "Ben Okafor") i))) (headless-click! h x y)
    (check-equal? (lawyer-of o "License audit") 2) (check-false (asking? r))))
(test-case "a press on anything else does nothing, and Escape ends it"
  (define-values (o h r) (ask-hand-over!))
  (define-values (x y) (middle (first (places r "Harbor Foods")))) (headless-click! h x y)
  (check-true (asking? r)) (headless-key! h 'escape) (check-false (asking? r)) (check-equal? (lawyer-of o "License audit") 3))
(test-case "by the keys, and as a screen reader does it"
  (define-values (o h r) (ask-hand-over!)) (headless-key! h 'down) (headless-key! h 'down) (headless-key! h 'down) (headless-key! h #\return)
  (check-equal? (lawyer-of o "License audit") 2)
  (define-values (o2 h2 r2) (ask-hand-over!)) ((hash-ref (accessibility-node-actions (named (nodes h2) "Ben Okafor")) 'press) #f)
  (check-equal? (lawyer-of o2 "License audit") 2))
(test-case "what goes away while it is asked for can't be chosen, and a command on what went away doesn't run"
  (define-values (o h r) (ask-hand-over!)) (office-remove! o (by o "Ben Okafor")) (headless-frame! h)
  (check-equal? (remove-duplicates (titles (nodes h))) '("Ada Birch" "Clara Voss"))
  (define-values (o2 h2 r2) (ask-hand-over!)) (define ben (first (places r2 "Ben Okafor"))) (office-remove! o2 (by o2 "License audit"))
  (define-values (x y) (middle ben)) (headless-frame! h2) (headless-click! h2 x y)
  (check-equal? (signal-peek (office-said o2)) "This matter no longer exists."))
(test-case "a changed value is given as it is now, not as it was shown"
  (define got #f) (define-values (o h r) (open)) (define ada (by o "Ada Birch"))
  (define c (command 'look "Look" lawyer-kind (lambda (l) (set! got l))))
  (office-set! o (struct-copy lawyer ada [room 99]))
  (perform-command! r c ada #:now (lambda (v) (office-now o v)) #:say void) (check-equal? (lawyer-room got) 99))
(test-case "a name in the text stays the thing while the text is edited"
  (define-values (o h r) (open)) (define v (office-note o)) (define was (shown-bounds (second (places r "Tern Robotics"))))
  (text-view-dispatch! v (let ([d (text-view-document v)]) (make-transaction d #:changes (changes-single (editor-state-length d) 0 0 "On this ")))) (headless-frame! h)
  (define p (filter (lambda (p) (eqv? (cadddr p) 14)) (property-set->list (editor-state-properties (text-view-document v)))))
  (check-equal? (length p) 1) (check-equal? (length (places r "Tern Robotics")) 3))
(test-case "an extension sees nothing of the window; it may ask, and gets what the person chose"
  (define-values (o h r) (open)) (define e (make-owner "Notes add-on"))
  (check-exn #rx"Notes add-on" (lambda () (call-as-owner e (lambda () (shown-objects r values)))))
  (check-exn #rx"Notes add-on" (lambda () (call-as-owner e (lambda () (shown-object-at r 100 80 values)))))
  (define got '()) (allow-asking! client?) (call-as-owner e (lambda () (ask-for-object! r client? #:prompt "Which client?" #:on-answer (lambda (v) (set! got (cons (cons v (current-owner)) got))))))
  (headless-frame! h) (define-values (x y) (middle (first (places r "Harbor Foods")))) (headless-click! h x y)
  (check-equal? got (list (cons (by o "Harbor Foods") e))))
(test-case "an error names the extension that caused it"
  (define-values (o h r) (open)) (define c (findf (lambda (c) (eq? (cmd-id c) 'broken)) (billing-commands o)))
  (define m (with-handlers ([exn:fail? exn-message]) (perform-command! r c (by o "Harbor Foods") #:now values #:say void)))
  (display m) (check-regexp-match #rx"broken: broke its own contract.*promised: string.*produced: 42.*blaming: Billing add-on" m))
(test-case "a screen reader and a door are told the name and nothing else of the value"
  (define-values (o h r) (open))
  (define said (format "~s" (accessibility-tree* (office-view o))))
  (check-regexp-match #rx"Harbor Foods" said) (check-false (regexp-match? #rx"Retainer|Hourly" said)))

(test-case "an extension can't look at what is shown through a test of its own"
  (define-values (o h r) (open)) (define e (make-owner "Notes add-on")) (define seen '())
  (check-exn #rx"Notes add-on" (lambda () (call-as-owner e (lambda () (ask-for-object! r (lambda (v) (set! seen (cons v seen)) #f) #:prompt "?" #:on-answer void)))))
  (check-equal? seen '()) (check-false (asking? r)))
(test-case "in an extension's own view the menu is the program's, and what it shows can be pointed at"
  (define o (make-office)) (define e (make-owner "Notes add-on")) (define ben (by o "Ben Okafor"))
  (define h (make-headless (column (owned-view e (lambda () (text "Ben, by the add-on" #:presents ben))) (office-view o)) #:width 620 #:height 700 #:theme light-theme))
  (define r (headless-root h)) (office-attach! o r) (headless-frame! h)
  (right! h (first (places r "Ben, by the add-on")))
  (check-not-false (member "Change details" (titles (nodes h)))) (headless-key! h 'escape)
  (check-equal? (length (filter (lambda (s) (eq? (shown-value s) ben)) (shown-objects r values))) 5))
