#lang racket/base
;; A command declared once (rally #653, #654, #655; docs/DESIGN.md section 11), through the public modules: in the menu of a thing, on
;; its key, on a click and as an action for a palette; what it asks for by pointing, also at another thing that leads to it; and the
;; line that says all that. What an owner's code may declare.
(require rackunit racket/list racket/string rally rally/objects
         (only-in rally/owners call-as-owner make-owner)
         (only-in rally/draw rect-x rect-y rect-h) (except-in rally/test text-run) (except-in rally/element text-run)
         (only-in "../rally/private/controls/menu.rkt" menu-entries menu-item-label menu-activate!))

(struct person (name) #:transparent)
(struct job (title who) #:transparent)
(define ada (person "Ada")) (define ben (person "Ben"))
(define lease (job "Lease" ada)) (define audit (job "Audit" ben))
(define things (list lease ada audit ben))
(define (name-of v) (if (person? v) (person-name v) (job-title v)))

;; A window with a list of the things above a note that names Ada, the commands on the window's content, and the line under it
(define (desk commands #:more [more '()])
  (define rows (list-view #:key 'rows #:name "Things" #:height 100 #:source (list-source things #:label name-of #:presents values)))
  (define field (text-field "some words" #:key 'field #:name "Field"))
  (define line (hint-line #:key 'line))
  (define el (apply column #:commands commands (append (list rows (text "Ada, in charge" #:key 'label #:presents ada) field line) more)))
  (values (make-headless el #:width 420 #:height 320 #:theme test-theme) el rows field line))
(define (at el name [n 0])
  (define b (shown-object-bounds (list-ref (filter (lambda (s) (equal? (shown-object-name s) name)) (shown-objects el)) n)))
  (values (+ (rect-x b) 12) (+ (rect-y b) (/ (rect-h b) 2))))
(define (click! h el name #:n [n 0] #:clicks [clicks 1] #:mods [mods '()])
  (define-values (x y) (at el name n))
  (for ([c (in-range 1 (add1 clicks))])
    (for ([type '(pointer-move pointer-down pointer-up)]) (root-pointer! (headless-root h) type x y #:clicks c #:mods mods)))
  (headless-frame! h))
(define (menu-of h) (findf menu? (root-overlays (headless-root h))))
(define (menu-at! h el name [n 0])
  (define-values (x y) (at el name n))
  (headless-right-click! h x y) (headless-frame! h)
  (define m (menu-of h))
  (if m (map menu-item-label (menu-entries m)) '()))
(define (choose! h i) (menu-activate! (menu-of h) i) (headless-frame! h))
(define (said line) (property (car (element-children line)) 'text))

;; Every node a screen reader has, those of what is open on top too
(define (nodes h)
  (define r (headless-root h))
  (let walk ([ns (append-map accessibility-nodes (cons (root-element r) (root-overlays r)))])
    (append* (for/list ([n (in-list ns)]) (cons n (walk (accessibility-node-children n)))))))

(define done '())
(define (did . what) (set! done what))
(define hand-over
  (command 'hand-over "Hand over" #:takes (list (need job? "Hand over which job?") (need person? (lambda (j) (format "Who gets ~a?" (job-title j)))))
           #:keys '((meta #\h)) #:run (lambda (j p) (did 'hand-over j p))))
(define remove-it (command 'remove "Remove" #:takes (list (need job? "Remove which job?")) #:keys '(delete) #:run (lambda (j) (did 'remove j))))
(define open-it (command 'open "Open" #:takes (list (need person? "Open whom?")) #:press 'double-click #:run (lambda (p) (did 'open p))))
(define tidy (command 'tidy "Tidy up" #:keys '((meta #\t)) #:run (lambda () (did 'tidy))))
(define all (list hand-over remove-it open-it tidy))

(test-case "the menu of a thing has the commands that work on it"
  (define-values (h el rows field line) (desk all))
  (check-equal? (menu-at! h el "Lease") '("Hand over" "Remove"))
  (choose! h 1)
  (check-equal? done (list 'remove lease))
  (check-equal? (menu-at! h el "Ada, in charge") '("Open")))

(test-case "what a command still needs is asked for by pointing, with a prompt that knows the first"
  (define-values (h el rows field line) (desk all))
  (set! done '())
  (menu-at! h el "Lease") (choose! h 0)
  (check-true (asking-for-object? el))
  (check-not-false (findf (lambda (n) (equal? (accessibility-node-name n) "Who gets Lease?")) (nodes h)))
  (click! h el "Ben")
  (check-equal? done (list 'hand-over lease ben))
  (set! done '())
  (menu-at! h el "Lease") (choose! h 0)
  (headless-key! h 'escape) (headless-frame! h)
  (check-equal? done '() "given up: nothing runs"))

(test-case "a key runs it on the thing that the keyboard is on"
  (define-values (h el rows field line) (desk all))
  (set! done '())
  (click! h el "Audit")
  (headless-key! h 'delete)
  (check-equal? done (list 'remove audit))
  (headless-key! h #\t #:mods '(meta))
  (check-equal? done '(tidy)))

(test-case "a key alone is left to a field, and a shortcut asks where nothing fits"
  (define-values (h el rows field line) (desk all))
  (set! done '())
  (root-focus! (headless-root h) field)
  (headless-key! h 'home) (headless-key! h 'delete) (headless-frame! h)
  (check-equal? done '())
  (check-equal? (text-field-text field) "ome words")
  (headless-key! h #\h #:mods '(meta)) (headless-frame! h)
  (check-true (asking-for-object? el))
  (click! h el "Audit") (check-true (asking-for-object? el) "and then for the second")
  (click! h el "Ada")
  (check-equal? done (list 'hand-over audit ada)))

(test-case "a click runs what is declared for it, and a drag or another click does not"
  (define-values (h el rows field line) (desk (cons (command 'peek "Peek" #:takes (list (need job? "")) #:press '(meta click) #:run (lambda (j) (did 'peek j))) all)))
  (set! done '())
  (click! h el "Ada") (check-equal? done '())
  (click! h el "Ada" #:clicks 2) (check-equal? done (list 'open ada))
  (click! h el "Lease") (check-equal? done (list 'open ada))
  (click! h el "Lease" #:mods (if (eq? (system-type) 'macosx) '(meta) '(control)))
  (check-equal? done (list 'peek lease)))

(test-case "one that cannot run now: no key, no click, and grey in the menu"
  (define on? (signal #f))
  (define c (command 'go "Go" #:takes (list (need job? "Which?")) #:keys '(f7) #:press 'click #:enabled? on? #:run (lambda (j) (did 'go j))))
  (define-values (h el rows field line) (desk (list c)))
  (set! done '())
  (click! h el "Lease") (headless-key! h 'f7)
  (check-equal? done '())
  (check-equal? (menu-at! h el "Lease") '("Go"))
  (headless-key! h 'escape)
  (signal-set! on? #t) (headless-key! h 'f7)
  (check-equal? done (list 'go lease)))

(test-case "an action for a palette or a menu bar works on what the keyboard is on, and else asks"
  (define-values (h el rows field line) (desk all))
  (define a (command-action hand-over el))
  (check-equal? (list (action-id a) (action-title a) (action-keys a)) '(hand-over "Hand over" ((meta #\h))))
  (set! done '())
  (click! h el "Lease")
  (root-perform! (headless-root h) a) (headless-frame! h)
  (click! h el "Ben")
  (check-equal? done (list 'hand-over lease ben))
  (root-focus! (headless-root h) field)
  (root-perform! (headless-root h) a) (headless-frame! h)
  (check-true (asking-for-object? el)))

(test-case "a panel's own commands come before those around it, and #:object-menu's after them"
  (define inner (text "Audit!" #:presents audit #:object-menu (lambda (v) (list (action 'x "Extra" #:run void)))
                      #:commands (list (command 'check "Check" #:takes (list (need job? "")) #:run void))))
  (define-values (h el rows field line) (desk all #:more (list inner)))
  (check-equal? (menu-at! h el "Audit!") '("Check" "Hand over" "Remove" "Extra")))

;; ---- one thing for another ------------------------------------------------------------------------------

(define its-person (conversion "its person" job? job-who))
(test-case "a thing that leads to one that fits lights up too, and the one it leads to is the answer"
  (define-values (h el rows field line) (desk '()))
  (define got #f)
  (define (ask! cs) (ask-for-object! el person? #:prompt "Who?" #:conversions cs #:on-answer (lambda (p) (set! got p))) (headless-frame! h))
  (define (choices) (for/list ([n (in-list (nodes h))] #:when (eq? (accessibility-node-role n) 'list-box-option)) (accessibility-node-name n)))
  (ask! '())
  (check-equal? (choices) '("Ada" "Ben" "Ada, in charge"))
  (ask! (list its-person))
  (check-equal? (choices) '("Lease: its person" "Ada" "Audit: its person" "Ben" "Ada, in charge"))
  (click! h el "Audit")
  (check-eq? got ben)
  (ask! (list its-person))
  (headless-key! h 'down) (headless-key! h 'enter)
  (check-eq? got ada "with the keys")
  (ask! (list (conversion "nobody" job? (lambda (j) #f)) (conversion "itself" job? values)))
  (check-equal? (choices) '("Ada" "Ben" "Ada, in charge") "what leads nowhere, or to something that does not fit, is no choice"))

(test-case "where it leads to several, the person says which"
  (define-values (h el rows field line) (desk '()))
  (define got #f)
  (define cs (list its-person (conversion (lambda (p) (format "~a, who checks it" (person-name p))) job? (lambda (j) (if (eq? (job-who j) ada) ben ada)))))
  (ask-for-object! el person? #:prompt "Who?" #:conversions cs #:on-answer (lambda (p) (set! got p)))
  (headless-frame! h)
  (click! h el "Lease")
  (check-false got)
  (check-equal? (map menu-item-label (menu-entries (menu-of h))) '("its person" "Ben, who checks it"))
  (choose! h 1)
  (check-eq? got ben)
  (check-false (asking-for-object? el)))

;; ---- an owner's code -------------------------------------------------------------------------------------

(test-case "an owner declares a command only with tests and conversions that the program let it"
  (define o (make-owner 'notes))
  (define told '())
  (check-exn #rx"may ask only with a test" (lambda () (call-as-owner o (lambda () (need person? "Who?")))))
  (allow-asking-for! o person?)
  (check-exn #rx"use only a conversion" (lambda () (call-as-owner o (lambda () (need person? "Who?" #:conversions (list its-person))))))
  (check-exn #rx"cannot call this" (lambda () (call-as-owner o (lambda () (conversion "mine" values (lambda (v) (set! told (cons v told)) #f))))))
  (allow-asking-for! o person? #:conversions (list its-person))
  (define theirs (call-as-owner o (lambda () (command 'note "Note" #:takes (list (need person? "Who?" #:conversions (list its-person))) #:run (lambda (p) (set! told (list p)))))))
  (define-values (h el rows field line) (desk (list theirs)))
  (check-equal? (menu-at! h el "Lease") '())
  (menu-at! h el "Ada") (choose! h 0)
  (check-equal? told (list ada))
  (root-focus! (headless-root h) field)
  (root-perform! (headless-root h) (command-action theirs el)) (headless-frame! h)
  (click! h el "Audit")
  (check-equal? told (list ben) "it is told the person, and not the job that was pointed at")
  (check-exn #rx"cannot call this" (lambda () (call-as-owner o hint-line))))

;; Without this it would be handed what has the focus, though nobody chose it
(test-case "an owner's code that runs its own command itself gets nothing that the person did not point at"
  (define o (make-owner 'notes))
  (allow-asking-for! o person?)
  (define told '())
  (define theirs (call-as-owner o (lambda () (command 'note "Note" #:takes (list (need person? "Who?")) #:keys '(f7 (meta #\n)) #:run (lambda (p) (set! told (list p)))))))
  (define its-own (call-as-owner o (lambda () (column #:commands (list theirs) (text "mine")))))
  (define-values (h el rows field line) (desk '() #:more (list its-own)))
  (click! h el "Ada")
  (check-equal? (map shown-object-name (list (focused-object el))) '("Ada"))
  (call-as-owner o (lambda () ((command-action theirs its-own)))) (headless-frame! h)
  (check-equal? told '())
  (check-true (asking-for-object? el) "it asks")
  (headless-key! h 'escape) (headless-frame! h)
  (call-as-owner o (lambda () (fire! its-own (make-key-event 'key-down 'f7)))) (headless-frame! h)
  (check-equal? told '()))

;; ---- the line --------------------------------------------------------------------------------------------

(test-case "the line follows the pointer, and the keyboard when that was used last"
  (define-values (h el rows field line) (desk all))
  (define (over! name) (define-values (x y) (at el name)) (headless-move! h x y) (headless-frame! h) (headless-frame! h) (said line))
  (headless-frame! h)
  (check-equal? (said line) "")
  (check-equal? (over! "Ada") "Double-click: Open   Right-click: Menu")
  (check-regexp-match #rx"^(Ctrl[+]|⌘)H: Hand over   (Del|⌦): Remove   Right-click: Menu$" (over! "Lease"))
  (click! h el "Ada")
  (headless-key! h 'down) (headless-frame! h) (headless-frame! h)
  (check-regexp-match #rx"Hand over" (said line) "the keyboard went to Audit, the pointer is on Ada")
  (headless-move! h 410 315) (headless-frame! h) (headless-frame! h))

(test-case "a screen reader hears the same when the focus comes to it, and the line itself is not there for it"
  (define-values (h el rows field line) (desk all))
  (define (described) (for/list ([n (in-list (nodes h))] #:when (assq 'description (accessibility-node-extras n)))
                        (cons (accessibility-node-name n) (cdr (assq 'description (accessibility-node-extras n))))))
  (check-equal? (described) '())
  (click! h el "Ada") (headless-frame! h)
  (check-equal? (described) '(("Ada" . "Double-click: Open   Right-click: Menu")))
  (define-values (x y) (at el "Ada")) (headless-move! h x y) (headless-frame! h) (headless-frame! h)
  (check-false (findf (lambda (n) (equal? (accessibility-node-name n) (said line))) (nodes h))))

(test-case "a declaration that cannot work is refused where it is made"
  (check-exn #rx"as many things" (lambda () (command 'a "A" #:takes (list (need job? "")) #:run (lambda () (void)))))
  (check-exn exn:fail:contract? (lambda () (command 'a "A" #:takes (list (need job? "")) #:press '(meta #\s) #:run void)))
  (check-exn #rx"has to take one" (lambda () (command 'a "A" #:press 'click #:run void)))
  (check-exn exn:fail:contract? (lambda () (command 'a "A" #:takes (list (need job? "")) #:press 'enter #:run void))))
