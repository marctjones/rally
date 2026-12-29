#lang racket/base
;; Records declared once, the forms made from them, the dialog that asks for one, and commands that need one (rally #595)
(require rackunit racket/list racket/string rally rally/forms rally/objects
         (only-in rally/owners call-as-owner make-owner)
         (only-in rally/draw rect-x rect-y) (except-in rally/test text-run) (except-in rally/element text-run)
         (only-in "../rally/private/base/record.rkt" unset) (only-in "../rally/private/tree/command.rkt" command-run-on))

(define-record server
  [name "Name" (text-value #:validate (lambda (s) (and (string=? s "") "A server has a name")))]
  [port "Port" (number-value #:min 1 #:max 65535) #:default 80 #:help "80 for most"]
  [kind "Kind" (choice-value '(web mail) #:label symbol->string)]
  [secure? "Encrypt" (boolean-value)])

(define-record visit
  [day "Day" (text-value #:format number->string #:parse (parse-with string->number "A day of the year"))]
  [hours "Hours" (number-value #:min 0 #:max 24 #:decimals 1)]
  [note "Note" (text-value #:lines 3)])

(define (type! h s) (for ([c (in-string s)]) (headless-key! h c)) (headless-frame! h))
(define (all-text h)
  (define r (headless-root h))
  (for*/list ([o (in-list (cons (root-element r) (root-overlays r)))] [e (in-list (cons o (element-descendants o)))]
              #:when (and (string? (element-text e)) (property e 'visible?)))
    (element-text e)))
(define (element-text e) (and (eq? (element-type e) text-type) (property e 'text)))
(define (dialog-of h) (let ([os (root-overlays (headless-root h))]) (and (pair? os) (first os))))
(define (form-of h) (findf record-form? (element-descendants (dialog-of h))))
(define (window el) (define h (make-headless el #:width 700 #:height 520 #:theme test-theme)) (headless-frame! h) h)

;; ---- the struct ------------------------------------------------------------------------------------------

(test-case "the declaration gives a struct that takes only what is right"
  (define s (server "main" 80 'web #f))
  (check-equal? (server-port s) 80)
  (check-equal? s (server "main" 80 'web #f))
  (check-equal? (server-port (struct-copy server s [port 81])) 81)
  (check-exn #rx"server: Port: From 1 to 65535.*port: 0" (lambda () (server "main" 0 'web #f)))
  (check-exn #rx"Name: A server has a name" (lambda () (struct-copy server s [name ""])))
  (check-exn #rx"Name: Enter a text" (lambda () (server 'main 80 'web #f)))
  (check-exn #rx"Port: Enter a whole number" (lambda () (server "main" 80.5 'web #f)))
  (check-exn #rx"Kind: Choose one" (lambda () (server "main" 80 'ftp #f)))
  (check-exn #rx"Encrypt: Yes or no" (lambda () (server "main" 80 'web 1)))
  (check-exn #rx"Encrypt" (lambda () (server "main" 80 'web unset)))
  (check-exn #rx"Day" (lambda () (visit "x" 1.0 "")))
  (check-equal? (visit-hours (visit 12 1.5 "")) 1.5))

(test-case "a record is made from a hash, or what is wrong is said"
  (check-equal? (hash->record server-record (hasheq 'name "a" 'kind 'mail)) (server "a" 80 'mail #f))
  (check-equal? (record-problems-each (hash->record server-record (hasheq 'port 0 'colour "red")))
                '((colour . "There is no such field") (name . "A server has a name") (port . "From 1 to 65535") (kind . "Choose one")))
  (check-equal? (record->hash server-record (server "a" 80 'mail #f)) (hasheq 'name "a" 'port 80 'kind 'mail 'secure? #f))
  (check-exn #rx"not a record of this" (lambda () (record->hash server-record 5))))

(test-case "a declaration that contradicts itself is refused"
  (check-exn #rx"over #:max" (lambda () (number-value #:min 3 #:max 2)))
  (check-exn #rx"go together" (lambda () (text-value #:format number->string)))
  (check-exn #rx"several lines" (lambda () (text-value #:lines 3 #:validate void)))
  (check-exn #rx"declared twice" (lambda () (parameterize ([current-namespace (make-base-namespace)])
                                              (namespace-require 'rally/records)
                                              (eval '(define-record a [x "X" (boolean-value)] [x "Y" (boolean-value)]))))))

(test-case "the declaration loads nothing that draws"
  (parameterize ([current-namespace (make-base-empty-namespace)])
    (namespace-require 'rally/records)
    (check-false (module-declared? '(lib "rally/private/drawing/gfx.rkt") #f))))

;; ---- a form over a record ------------------------------------------------------------------------------

(test-case "a form made from the declaration shows a record and reports new ones, all right"
  (define now (signal (server "main" 80 'web #f)))
  (define form (record-form server-record now #:on-change (lambda (s) (signal-set! now s))))
  (define h (window form))
  (define (control k) (record-form-control form k))
  (check-true (number-field? (control 'port)))
  (check-equal? (choice-selection (control 'kind)) 0)
  (check-not-false (member "80 for most" (all-text h)))
  (root-focus! (headless-root h) (number-field-text-field (control 'port))) (headless-key! h #\a #:mods '(meta)) (type! h "443")
  (check-equal? (signal-ref now) (server "main" 443 'web #f))
  (type! h "99999")
  (check-equal? (server-port (signal-ref now)) 44399 "the last right one")
  (check-equal? (record-form-check! form) '(("Port" . "From 1 to 65535")))
  (headless-frame! h)
  (check-false (member "80 for most" (all-text h)) "what is wrong takes the place of the help"))

(test-case "a field's own control is used, and a wrong value from it is not reported"
  (define report #f)
  (define odd (form-entry (lambda (value label report! problem!) (set! report report!) (button label #:action void)) 'beside))
  (define-record one [n "N" (number-value #:max 9) #:default 1 #:entry odd])
  (define got '())
  (define form (record-form one-record (one 1) #:on-change (lambda (r) (set! got (cons r got)))))
  (define h (window form))
  (report 10) (headless-frame! h)
  (check-equal? got '())
  (check-not-false (member "At most 9" (all-text h)))
  (report 9) (headless-frame! h)
  (check-equal? got (list (one 9)))
  (check-equal? (record-form-check! form) '()))

(test-case "help is what a screen reader says of the control"
  (define form (record-form server-record (server "main" 80 'web #f)))
  (define h (window form))
  (define (nodes ns) (append* (for/list ([n (in-list ns)]) (cons n (nodes (accessibility-node-children n))))))
  (define port (findf (lambda (n) (and (equal? (accessibility-node-name n) "Port") (eq? (accessibility-node-role n) 'spin-button))) (nodes (accessibility-nodes form))))
  (check-equal? (cdr (assq 'description (accessibility-node-extras port))) "80 for most"))

(define (choose-kind! h) (define c (record-form-control (form-of h) 'kind)) (define f (root-focused (headless-root h)))
  (root-focus! (headless-root h) c) (headless-key! h 'enter) (headless-key! h 'down) (headless-key! h 'enter) (root-focus! (headless-root h) f) (headless-frame! h))
(define (press! h label)
  (define b (element-absolute-bounds (findf (lambda (e) (and (button? e) (equal? (accessibility-node-name (car (accessibility-nodes e))) label))) (element-descendants (dialog-of h)))))
  (for ([type '(pointer-move pointer-down pointer-up)]) (root-pointer! (headless-root h) type (+ (rect-x b) 5) (+ (rect-y b) 5) #:clicks 1))
  (headless-frame! h))

;; ---- the dialog -------------------------------------------------------------------------------------------

(define (asking #:start [start #f] #:check [check #f] #:declaration [d server-record])
  (define b (button "Behind")) (define h (window (column b)))
  (define got 'nothing)
  (root-focus! (headless-root h) b)
  (ask-for-record! b d #:title "New server" #:done "Create" #:start start #:check check #:on-answer (lambda (v) (set! got v)))
  (headless-frame! h)
  (values h (lambda () got) b))

(test-case "a dialog begins with the defaults, says what is missing, and answers with a record"
  (define-values (h got b) (asking))
  (define (control k) (record-form-control (form-of h) k))
  (check-equal? (choice-selection (control 'kind)) #f)
  (check-equal? (text-field-text (number-field-text-field (control 'port))) "80")
  (press! h "Create")
  (check-equal? (got) 'nothing)
  (check-not-false (member "A server has a name" (all-text h)))
  (check-not-false (member "Choose one" (all-text h)))
  (type! h "main")
  (headless-key! h 'enter) (headless-frame! h)
  (check-equal? (got) 'nothing "a kind is not chosen yet")
  (check-false (member "A server has a name" (all-text h)))
  (choose-kind! h)
  (check-false (member "Choose one" (all-text h)))
  (press! h "Create")
  (check-equal? (got) (server "main" 80 'web #f)))

(test-case "a record or a hash of known parts is what it begins with"
  (define-values (h got b) (asking #:start (server "main" 25 'mail #t)))
  (headless-key! h 'enter) (headless-frame! h)
  (check-equal? (got) (server "main" 25 'mail #t))
  (check-false (dialog-of h))
  (check-eq? (root-focused (headless-root h)) b "the focus is back")
  (define-values (h2 got2 b2) (asking #:start (hasheq 'kind 'web)))
  (type! h2 "x") (headless-key! h2 'enter)
  (check-equal? (got2) (server "x" 80 'web #f))
  (check-exn #rx"a part that the record does not" (lambda () (asking #:start (hasheq 'colour 1)))))

(test-case "Escape answers #f, once"
  (define times 0)
  (define b (button "Behind")) (define h (window (column b)))
  (ask-for-record! b server-record #:title "New" #:on-answer (lambda (v) (check-false v) (set! times (add1 times))))
  (headless-frame! h) (headless-key! h 'escape) (headless-frame! h)
  (check-equal? times 1)
  (check-false (dialog-of h)))

(test-case "a check of the whole record is said in the dialog, until something changes"
  (define (check s) (and (eq? (server-kind s) 'mail) (= (server-port s) 80) "Mail does not use port 80"))
  (define-values (h got b) (asking #:start (server "m" 80 'mail #f) #:check check))
  (headless-key! h 'enter) (headless-frame! h)
  (check-equal? (got) 'nothing)
  (check-not-false (member "Mail does not use port 80" (all-text h)))
  (type! h "x")
  (check-false (member "Mail does not use port 80" (all-text h))))

(test-case "a number and a value of the program's own may be empty until they are typed"
  (define-values (h got b) (asking #:declaration visit-record))
  (press! h "Create")
  (check-equal? (filter (lambda (t) (member t '("A day of the year" "Enter a number"))) (all-text h)) '("A day of the year" "Enter a number"))
  (type! h "12") (headless-key! h 'tab) (type! h "1") (headless-key! h 'up) (headless-key! h 'enter) (headless-frame! h)
  (check-equal? (got) (visit 12 2.0 "")))

;; ---- a command that needs one -----------------------------------------------------------------------------

(struct place (name))
(test-case "a command points for what is shown, and asks for the rest in a dialog"
  (define here (place "Here")) (define got #f)
  (define add (command 'add "Add a server" #:takes (list (need place? "Where?") (record-need server-record (lambda (p) (format "New server at ~a" (place-name p))) #:done "Add"))
                       #:run (lambda (p s) (set! got (list p s)))))
  (define label (text "Here" #:presents here))
  (define h (window (column #:commands (list add) label)))
  (define-values (x y) (let ([b (element-bounds label)]) (values (+ (rect-x b) 4) (+ (rect-y b) 4))))
  (headless-right-click! h x y) (headless-frame! h)
  (headless-key! h 'down) (headless-key! h 'enter) (headless-frame! h)
  (check-not-false (member "New server at Here" (all-text h)))
  (choose-kind! h)
  (type! h "s") (headless-key! h 'enter) (headless-frame! h)
  (check-equal? got (list here (server "s" 80 'web #f))))
(test-case "a command that begins with a record is no command on the records that are shown"
  (define made '())
  (define add (command 'add "New server" #:takes (list (record-need server-record "New server")) #:keys '(f7) #:run (lambda (s) (set! made (cons s made)))))
  (define s (server "main" 80 'web #f))
  (define label (button "main" #:presents s))
  (define h (window (column #:commands (list add) label)))
  (define-values (x y) (let ([b (element-bounds label)]) (values (+ (rect-x b) 4) (+ (rect-y b) 4))))
  (headless-right-click! h x y) (headless-frame! h)
  (check-false (dialog-of h) "no menu")
  (root-focus! (headless-root h) label) (headless-key! h 'f7) (headless-frame! h)
  (check-not-false (member "New server" (all-text h)) "the key asks for it")
  (check-exn #rx"has to take one" (lambda () (command 'a "A" #:takes (list (record-need server-record "")) #:press 'click #:run void))))

(test-case "a command that is run on things without a person checks them first"
  (define on? (signal #t)) (define got '())
  (define c (command 'go "Go" #:takes (list (need place? "") (record-need server-record "")) #:enabled? on? #:run (lambda (p s) (set! got (list p s)))))
  (define h (window (column (text "x")))) (define r (headless-root h))
  (define p (place "a")) (define s (server "main" 80 'web #f))
  (command-run-on c r (list p s))
  (check-equal? got (list p s))
  (check-exn #rx"another number of things" (lambda () (command-run-on c r (list p))))
  (check-exn #rx"does not take this" (lambda () (command-run-on c r (list s s))))
  (check-exn #rx"does not take this" (lambda () (command-run-on c r (list p p))))
  (signal-set! on? #f)
  (check-exn #rx"not enabled" (lambda () (command-run-on c r (list p s)))))

(test-case "an extension's code opens no dialog of the program's"
  (define o (make-owner "Extension"))
  (define h (window (column (text "x"))))
  (call-as-owner o (lambda ()
    (check-exn exn:fail? (lambda () (ask-for-record! (headless-root h) server-record #:title "Password" #:on-answer void)))
    (check-exn exn:fail? (lambda () (record-need server-record "Password"))))))
