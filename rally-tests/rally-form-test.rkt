#lang racket/base
;; Fields that parse and check what is typed (elements/text-field.rkt) and forms over a record (controls/record-form.rkt):
;; rally #139.
(require rackunit racket/string "../rally/private/base/geom.rkt"
         "../rally/private/tree/element-author.rkt" (only-in "../rally/private/tree/element.rkt" element-style-states) "../rally/private/mechanisms/layout.rkt" "../rally/private/runtime/root.rkt" "../rally/private/tree/signal.rkt" "../rally/private/mechanisms/accessibility.rkt" "../rally/private/runtime/accessibility-bridge.rkt" "../rally/private/host/headless.rkt"
         "../rally/private/theme/default.rkt" "../rally/private/host/native/accesskit.rkt" "../rally/private/elements/text-field.rkt" "../rally/private/elements/button.rkt"
         "../rally/private/controls/simple.rkt" "../rally/private/controls/choice.rkt" "../rally/private/controls/record-form.rkt" "../rally/private/controls/text-area.rkt" "../rally/private/elements/text-view.rkt")

(define (type! hl s) (for ([c (in-string s)]) (headless-key! hl c)))
(define (focus! hl el) (root-focus! (headless-root hl) el) (headless-frame! hl))
(define (clear! hl) (headless-key! hl #\a #:mods '(meta)) (headless-key! hl 'backspace))
(define ->port (parse-with string->number "Enter a number"))
(define (port-problem n) (and (not (and (exact-integer? n) (<= 1 n 65535))) "Between 1 and 65535"))

;; a field of a port number in a window with a button to go to, and what it reported, newest first
(define (port-field value #:on-change [on-change void])
  (define changes '()) (define problems '()) (define entered '())
  (define f
    (text-field value #:name "Port" #:format number->string #:parse ->port #:validate port-problem
                #:on-change (lambda (v) (set! changes (cons v changes)) (on-change v))
                #:on-problem (lambda (m) (set! problems (cons m problems)))
                #:on-enter (lambda (v) (set! entered (cons v entered)))))
  (define b (button "OK"))
  (define hl (make-headless (column f b) #:theme light-theme))
  (focus! hl f)
  (values f b hl (lambda () changes) (lambda () problems) (lambda () entered)))

(test-case "a field shows a value's text and reports values, never a wrong one"
  (define-values (f b hl changes problems entered) (port-field 80))
  (check-equal? (text-field-text f) "80")
  (check-equal? (text-field-value f) 80)
  (type! hl "80")
  (check-equal? (changes) '(8080 808))
  (type! hl "x")
  (check-equal? (text-field-text f) "8080x")
  (check-equal? (text-field-value f) 8080 "the last right value stays")
  (headless-key! hl 'backspace)
  (check-equal? (changes) '(8080 808) "the same value again is no change")
  (check-equal? (problems) '() "nothing is called wrong while it is being typed"))

(test-case "a field that does something at Return offers 'submit, which does the same (#404)"
  (define-values (f b hl changes problems entered) (port-field 80))
  (define (act! name arg) ((hash-ref (accessibility-node-actions (car (accessibility-nodes f))) name) arg) (headless-frame! hl))
  (act! 'set-value "81") (act! 'submit #f)
  (check-equal? (entered) '(81))
  (act! 'set-value "x") (act! 'submit #f)
  (check-equal? (entered) '(81))
  (check-equal? (text-field-problem f) "Enter a number")
  (define plain (text-field "")) (void (make-headless plain #:theme light-theme))
  (check-false (hash-ref (accessibility-node-actions (car (accessibility-nodes plain))) 'submit #f)))

(test-case "a problem shows when the field is left, and goes as soon as the text is right"
  (define-values (f b hl changes problems entered) (port-field 80))
  (clear! hl) (type! hl "7x")
  (check-false (text-field-problem f))
  (focus! hl b)
  (check-equal? (text-field-problem f) "Enter a number")
  (check-equal? (text-field-text f) "7x" "what was typed stays")
  (check-not-false (memq 'invalid (element-style-states f)))
  (focus! hl f)
  (headless-key! hl 'end) (type! hl "0")
  (check-equal? (text-field-problem f) "Enter a number")
  (headless-key! hl 'backspace) (headless-key! hl 'backspace)
  (check-false (text-field-problem f))
  (type! hl "000000")
  (check-false (text-field-problem f) "a new one waits again")
  (headless-key! hl 'enter)
  (check-equal? (text-field-problem f) "Between 1 and 65535")
  (check-equal? (entered) '() "Enter with a wrong text enters nothing")
  (check-equal? (problems) '("Between 1 and 65535" #f "Enter a number")))

(test-case "Enter gives the value; a field that was not typed in is not checked when left"
  (define-values (f b hl changes problems entered) (port-field 0))
  (focus! hl b)
  (check-false (text-field-problem f))
  (check-equal? (text-field-check! f) "Between 1 and 65535" "but a program can ask")
  (focus! hl f) (clear! hl) (type! hl "443") (headless-key! hl 'enter)
  (check-equal? (entered) '(443)))

(test-case "the text stays as typed while it stands for the value, and becomes the value's own when the field is left"
  (define v (signal 1))
  (define-values (f b hl changes problems entered) (port-field v #:on-change (lambda (n) (signal-set! v n))))
  (clear! hl) (type! hl "007")
  (check-equal? (signal-ref v) 7)
  (check-equal? (text-field-text f) "007")
  (focus! hl b)
  (check-equal? (text-field-text f) "7")
  (check-equal? (changes) '(7) "0 is no port")
  (check-equal? (problems) '()))

(test-case "a format that says less than the value does not change the value"
  (define reported '())
  (define f (text-field 3.14159 #:format (lambda (n) (real->decimal-string n 2)) #:parse ->port
                        #:on-change (lambda (v) (set! reported (cons v reported)))))
  (define b (button "OK"))
  (define hl (make-headless (column f b) #:theme light-theme))
  (focus! hl f) (clear! hl) (type! hl "2.71828") (focus! hl b)
  (check-equal? (text-field-text f) "2.72")
  (check-equal? (text-field-value f) 2.71828)
  (check-equal? (car reported) 2.71828))

(test-case "a value from outside replaces a wrong text; so does the same one, when it is set"
  (define v (signal 80))
  (define-values (f b hl changes problems entered) (port-field v))
  (type! hl "x") (focus! hl b)
  (check-equal? (text-field-problem f) "Enter a number")
  (signal-set! v 81) (headless-frame! hl)
  (check-equal? (text-field-text f) "81")
  (check-false (text-field-problem f))
  (check-false (memq 'invalid (element-style-states f)))
  (focus! hl f) (type! hl "y") (text-field-reset! f)
  (check-equal? (text-field-text f) "81")
  (signal-set! v 82) (headless-frame! hl)
  (check-equal? (text-field-text f) "82" "it still follows the signal after a reset")
  (define g (text-field 5 #:format number->string #:parse ->port))
  (define hl2 (make-headless (column g) #:theme light-theme))
  (focus! hl2 g) (type! hl2 "x") (text-field-check! g)
  (set-text-field-value! g 5)
  (check-equal? (list (text-field-text g) (text-field-problem g)) '("5" #f)))

(test-case "a value that is no text needs a format"
  (check-exn #rx"needs #:format" (lambda () (text-field 5)))
  (check-exn #rx"needs #:format" (lambda () (text-field (signal 'a))))
  (check-exn #rx"needs #:format" (lambda () (set-text-field-value! (text-field "a") 5))))

(test-case "assistive technology hears that a field is wrong, and why"
  (define-values (f b hl changes problems entered) (port-field 0))
  (define got #f)
  (define s (attach-accessibility! (headless-root hl) (lambda (u) (set! got (update->json u)))))
  (define (prop k) (hash-ref (hash-ref (cadr (assv (element-id f) (hash-ref got 'nodes))) 'properties) k #f))
  (check-false (prop 'invalid))
  (text-field-check! f) (headless-frame! hl)
  (check-equal? (prop 'invalid) "true")
  (check-equal? (prop 'description) "Between 1 and 65535")
  (detach-accessibility! s))

;; ---- a form over a record ---------------------------------------------------------------------------

(struct settings (name port wrap? theme) #:transparent)
(define fields
  (list (record-field settings name "Name" (text-entry #:validate (lambda (s) (and (string=? (string-trim s) "") "Give a name"))))
        (record-field settings port "Port" (text-entry #:format number->string #:parse ->port #:validate port-problem))
        (record-field settings wrap? "Wrap lines" (check-entry))
        (record-field settings theme "Theme" (choice-entry '(light dark) #:label (lambda (t) (string-titlecase (symbol->string t)))))))
(define (complaints el)
  (for/list ([d (in-list (element-descendants el))]
             #:when (and (text? d) (element-visible? d) (eq? (property d 'style-class) 'error)))
    (property d 'text)))
(define (in-window form) (make-headless form #:width 400 #:height 300 #:theme light-theme))

(test-case "a form shows a record and reports the record a change makes"
  (define start (settings "main" 80 #f 'light))
  (define current (signal start))
  (define form (record-form fields current #:on-change (lambda (new) (signal-set! current new))))
  (define hl (in-window form))
  (check-true (record-form? form))
  (focus! hl (record-form-control form 'port)) (type! hl "80")
  (check-equal? (signal-ref current) (settings "main" 8080 #f 'light))
  (focus! hl (record-form-control form 'wrap?)) (headless-key! hl #\space)
  (focus! hl (record-form-control form 'theme)) (headless-key! hl 'down)
  (check-equal? (signal-ref current) (settings "main" 8080 #t 'dark))
  (signal-set! current start) (headless-frame! hl)
  (check-equal? (text-field-text (record-form-control form 'port)) "80")
  (check-equal? (choice-selected (record-form-control form 'theme)) 'light)
  (check-false (property (record-form-control form 'wrap?) 'checked?)))

(test-case "given a plain record a form keeps its own"
  (define reported '())
  (define form (record-form fields (settings "" 80 #f 'light) #:on-change (lambda (r) (set! reported (cons r reported)))))
  (define hl (in-window form))
  (focus! hl (record-form-control form 'wrap?)) (headless-key! hl #\space)
  (focus! hl (record-form-control form 'name)) (type! hl "a")
  (check-equal? (car reported) (settings "a" 80 #t 'light)))

(test-case "a form says what is wrong below each field, and a check goes to the first"
  (define current (signal (settings "" 80 #f 'light)))
  (define form (record-form fields current #:on-change (lambda (new) (signal-set! current new))))
  (define hl (in-window form))
  (define name (record-form-control form 'name))
  (define places (map element-bounds (element-children form)))
  (focus! hl (record-form-control form 'port)) (type! hl "x")
  (check-equal? (complaints form) '())
  (check-equal? (record-form-check! form) '(("Name" . "Give a name") ("Port" . "Enter a number")))
  (headless-frame! hl)
  (check-eq? (root-focused (headless-root hl)) name)
  (check-equal? (complaints form) '("Give a name" "Enter a number"))
  (check-equal? (for/list ([k (in-list (element-children form))] #:unless (text? k)) (element-bounds k))
                (for/list ([k (in-list (element-children form))] [b (in-list places)] #:unless (text? k)) b)
                "a message moves no control")
  (type! hl "n") (headless-frame! hl)
  (check-equal? (complaints form) '("Enter a number"))
  (signal-update! current (lambda (r) (struct-copy settings r [port 81]))) (headless-frame! hl)
  (check-equal? (complaints form) '() "another value from outside ends the problem")
  (check-equal? (record-form-check! form) '()))

;; ---- what is typed and in no value (rally #301) -------------------------------------------------------

(test-case "a field says that what is typed is no value, before it calls it wrong"
  (define value (signal 80))
  (define-values (f b hl changes problems entered) (port-field value #:on-change (lambda (v) (signal-set! value v))))
  (define pending (text-field-pending? f))
  (define heard '())
  (signal-observe! pending (lambda (v) (set! heard (cons v heard))))
  (check-false (signal-ref pending))
  (type! hl "x")
  (check-true (signal-ref pending))
  (check-false (text-field-problem f) "nothing shows yet")
  (headless-key! hl 'backspace)
  (check-false (signal-ref pending))
  (type! hl "x") (text-field-reset! f)
  (check-false (signal-ref pending))
  (type! hl "x") (signal-set! value 90)
  (check-false (signal-ref pending) "another value from outside takes its place")
  (type! hl "x") (text-field-check! f)
  (check-true (signal-ref pending) "showing the problem does not change that")
  (check-equal? heard '(#t #f #t #f #t #f #t)))

(struct person (name age note) #:transparent)
(define (person-form p #:on-change [on-change void])
  (record-form (list (record-field person name "Name" (text-entry #:parse (lambda (s) (if (string=? s "") (invalid "A name") s))))
                     (record-field person age "Age" (number-entry #:min 0))
                     (record-field person note "Note" (text-area-entry #:lines 3)))
               p #:on-change on-change))

(test-case "a form says which fields hold what is not in the record"
  (define who (signal (person "" 36 "")))
  (define form (person-form who #:on-change (lambda (new) (signal-set! who new))))
  (define hl (make-headless form #:width 400 #:height 300 #:theme light-theme))
  (define pending (record-form-pending form))
  (check-equal? (signal-ref pending) '() "an empty name that was there is not typed")
  (focus! hl (car (filter text-field? (element-descendants (record-form-control form 'age)))))
  (type! hl "x")
  (check-equal? (signal-ref pending) '("Age") "in a control made of parts too")
  (focus! hl (record-form-control form 'name)) (type! hl "A") (headless-key! hl 'backspace)
  (check-equal? (signal-ref pending) '("Name" "Age"))
  (record-form-reset! form)
  (check-equal? (signal-ref pending) '()))

;; ---- a field of several lines (rally #302) ------------------------------------------------------------

(test-case "a text area edits a string, and keeps its caret and undo while the string is its own"
  (define s (signal "one"))
  (define area (text-area s #:name "Note" #:on-change (lambda (new) (signal-set! s new))))
  (define hl (make-headless (column #:align 'start area) #:width 400 #:height 300 #:theme light-theme))
  (focus! hl area)
  (headless-key! hl 'end) (headless-key! hl 'enter) (type! hl "two")
  (check-equal? (signal-ref s) "one\ntwo")
  (define-values (_a caret) (text-view-selection area))
  (check-equal? caret 7)
  (text-view-run! area 'undo)
  (check-not-equal? (signal-ref s) "one\ntwo")
  (check-equal? (signal-ref s) (text-area-text area))
  (signal-set! s "another") (headless-frame! hl)
  (check-equal? (text-area-text area) "another")
  (text-view-run! area 'undo)
  (check-equal? (signal-ref s) "another" "another text has nothing to undo"))

(test-case "a text area without a signal keeps what is typed, and is as high as its lines"
  (define said '())
  (define (area lines) (text-area "" #:lines lines #:on-change (lambda (v) (set! said (cons v said)))))
  (define a (area 2)) (define b (area 5))
  (define hl (make-headless (column #:align 'start a b) #:width 400 #:height 400 #:theme light-theme))
  (focus! hl a) (type! hl "ab")
  (check-equal? said '("ab" "a"))
  (check-equal? (text-area-text a) "ab")
  (define (height el) (rect-h (element-bounds el)))
  (check-true (< (height a) (height b)))
  (check-true (integer? (/ (- (height b) (height a)) 3))))

(test-case "a form's text area is a part of its record"
  (define form (person-form (person "Ada" 36 "one") #:on-change (lambda (new) (set! got new))))
  (define got #f)
  (define hl (make-headless form #:width 400 #:height 300 #:theme light-theme))
  (focus! hl (record-form-control form 'note)) (headless-key! hl 'end) (headless-key! hl 'enter)
  (check-equal? got (person "Ada" 36 "one\n")))

(test-case "a program can say what is wrong itself, and hears that a field is left, also with nothing typed (rally #597)"
  (define left 0)
  (define wrong (signal #f))
  (define f (text-field "" #:name "Name" #:problem wrong #:on-leave (lambda () (set! left (add1 left)))))
  (define b (button "OK"))
  (define hl (make-headless (column f b) #:theme light-theme))
  (focus! hl f)
  (check-equal? left 0)
  (focus! hl b)
  (check-equal? left 1)
  (signal-set! wrong "Enter your name")
  (check-equal? (text-field-problem f) "Enter your name")
  (check-not-false (memq 'invalid (element-style-states f)))
  (focus! hl f)
  (type! hl "A")
  (check-equal? (text-field-problem f) "Enter your name" "it is the program's to say when it is right")
  (signal-set! wrong #f)
  (check-false (text-field-problem f)))
