#lang racket/base
;; Each form of the language (rally/language, docs/LANGUAGE.md; rally #597), and what is said of a mistake before the program runs
(void (putenv "RALLY_HOST" "headless"))
(require (only-in "../rally/element.rkt" element-bounds) (only-in "../rally/draw.rkt" rect-x rect-y) "temp.rkt" "language-start.rkt" rackunit racket/port racket/runtime-path racket/string syntax/macro-testing "../rally/main.rkt" "../rally/test.rkt" (only-in "../rally/private/windows/window.rkt" root-window-title))
(define (says? w s) (pair? (find-all w #:name s)))
(define (press! w name) (click! (find w #:role 'button #:name name)))
(define-syntax-rule (in-a-window (w open) body ...) (let ([w open]) body ... (window-close! w)))

(module shown "../rally/language.rkt"
  (provide made typed)
  (state editing? #f)
  (state n 1)
  (state typed "abc")
  (define made 0)
  (define (note! e) (set! made (add1 made)) e)
  (window "Shown"
    (column
      (button "Edit" #:action (lambda () (set! editing? (not editing?))))
      (button "Count" #:action (lambda () (set! n (add1 n))))
      (if editing? (note! (text-field typed #:name "Field")) (text "reading"))
      (when (> n 1) (note! (text (format "big ~a" n))))
      (cond [(= n 1) (text "one")] [(= n 2) (text "two")] [else (text "many")])
      (let ([twice (* 2 n)]) (text (format "twice ~a" twice)))
      (text (if (even? n) "even" "odd")))))
(require (prefix-in shown: 'shown))
(test-case "a branch comes and goes, and what stays in it is not made again"
  (in-a-window (w (shown:open-main-window))
    (check-true (says? w "reading")) (check-true (says? w "one")) (check-true (says? w "twice 2")) (check-true (says? w "odd"))
    (check-equal? (find-all w #:name "big 1") '())
    (press! w "Count")
    (check-true (says? w "big 2")) (check-true (says? w "two")) (check-true (says? w "twice 4")) (check-true (says? w "even"))
    (press! w "Count")
    (check-true (says? w "big 3")) (check-true (says? w "many"))
    (check-equal? shown:made 1 "the text of the when was made once")
    (press! w "Edit")
    (check-false (says? w "reading"))
    (type! (find w #:name "Field" #:role 'text-input) "xyz")
    (press! w "Edit") (press! w "Edit")
    (check-true (string-contains? shown:typed "xyz") "the state kept what was typed")))

(module parts "../rally/language.rkt"
  (part (counter label start #:step [step 1])
    (state n start)
    (derived double (* 2 n))
    (row (text (format "~a: ~a/~a" label n double))
         (button "+" #:name (format "Add to ~a" label) #:action (lambda () (set! n (+ n step))))))
  (part (named-field label value) (row (text label) (text-field value #:name label)))
  (part (framed content) (column #:padding 4 content))
  (state title "First")
  (state name "Ada")
  (window (other who) #:title (format "About ~a" who) (text (format "This is ~a" who)))
  (window "Parts"
    (column (counter title 1) (counter "Second" 10 #:step 5) (named-field "Name" name) (framed (text (string-append "Hello " name)))
            (button "Rename" #:action (lambda () (set! title "Changed")))))
  (provide other))
(require (prefix-in parts: 'parts))
(test-case "a part has state of its own, follows its arguments, and writes to a state that it is given"
  (in-a-window (w (parts:open-main-window))
    (press! w "Add to First") (press! w "Add to Second")
    (check-true (says? w "First: 2/4")) (check-true (says? w "Second: 15/30"))
    (press! w "Rename")
    (check-true (says? w "Changed: 2/4") "the name followed, and the count stayed")
    (type! (find w #:name "Name" #:role 'text-input) "Grace")
    (check-true (says? w "Hello AdaGrace"))))
(test-case "a window with a name takes arguments"
  (in-a-window (w (parts:other "Rally")) (check-true (says? w "This is Rally"))))

(module many "../rally/language.rkt"
  (struct item (id name) #:transparent)
  (state items (list (item 1 "a") (item 2 "b")))
  (state suffix "")
  (window "Many"
    (column
      (each ([i items]) #:key (item-id i) #:gap 2
        (state open? #f)
        (row (text (string-append (item-name i) suffix (if open? " open" "")))
             (button (format "Open ~a" (item-id i)) #:action (lambda () (set! open? #t)))))
      (button "Change" #:action (lambda () (set! items (list (item 3 "c") (item 2 "B") (item 1 "a")))))
      (button "Suffix" #:action (lambda () (set! suffix "!"))))))
(require (prefix-in many: 'many))
(test-case "each item keeps its element and its state while its key is there"
  (in-a-window (w (many:open-main-window))
    (press! w "Open 2")
    (check-true (says? w "b open"))
    (press! w "Change")
    (check-true (says? w "c")) (check-true (says? w "B open"))
    (press! w "Suffix")
    (check-true (says? w "B! open"))))

(module given "../rally/language.rkt"
  (state from-signal #:from (signal 5))
  (state ready? #f)
  (define runs 0)
  (define go (action 'go "Go" #:enabled? ready? #:run (lambda () (set! runs (add1 runs)))))
  (state asked? #f)
  (provide from-signal runs asked?)
  (window #:title (if ready? "Ready" "Not ready")
    (column (button "Go" #:action go) (text (format "~a" from-signal)) (slider #:value from-signal #:min 0 #:max 10 #:name "Amount")
            (checkbox "Ready" #:checked? ready?) (button "Ask" #:action (lambda () (set! asked? #t)))
            (dialog #:open? asked? #:title "Sure?" (text "Really")))))
(require (prefix-in given: 'given))
(test-case "a title, an action and a control follow, and write to a signal of plain Racket"
  (in-a-window (w (given:open-main-window))
    (define root (window-root w))
    (check-equal? (root-window-title root) "Not ready")
    (press! w "Go")
    (check-equal? given:runs 0 "not enabled yet")
    (click! (find w #:role 'checkbox #:name "Ready"))
    (press! w "Go")
    (check-equal? given:runs 1)
    (check-equal? (root-window-title root) "Ready")
    (press! w "Ask")
    (check-true (says? w "Really"))
    (press! w "Cancel")
    (check-false given:asked? "the dialog wrote to the state that it was given")))

;; ---- mistakes ---------------------------------------------------------------------------------------

;; What compiling a module with these forms says
(define (compiling . forms)
  (parameterize ([current-namespace (make-base-namespace)])
    (with-handlers ([exn:fail? exn-message])
      (namespace-require 'rally/language)
      (eval (datum->syntax #f `(module m rally/language ,@forms)))
      (dynamic-require ''m #f)
      "")))
(define-syntax-rule (check-says rx form ...) (check-regexp-match rx (compiling 'form ...)))
(test-case "mistakes are said while the module compiles"
  (check-says #rx"did you mean #:action" (window "W" (button "B" #:acton void)))
  (check-says #rx"follows from state, and can't be set" (state n 1) (derived m (* 2 n)) (define (f) (set! m 3)))
  (check-says #rx"nothing could keep what a person enters" (state n "1") (derived m (string-append n "x")) (window "W" (text-field m #:name "M")))
  (check-says #rx"reads n once, and would not follow it" (state n 1) (define m (* 2 n)))
  (check-says #rx"did you mean #:width" (window "W" #:widht 3 (text "a")))
  (check-says #rx"opens by itself already" (window "W" (text "a")) (window "V" (text "a")))
  (check-says #rx"needs a #:key" (state xs '()) (window "W" (column (each ([x xs]) (text "a")))))
  (check-says #rx"did you mean #:step" (part (p #:step s) (text "a")) (window "W" (p #:stp 1)))
  (check-says #rx"a window needs an element" (window "W" #:width 3))
  (check-says #rx"text-field: it needs a #:name.*in: [(]text-field n[)]" (state n "1") (window "W" (text-field n)))
  (check-says #rx"#:action wants a procedure.*[(]lambda [(][)] [(]set! n 2[)][)]" (state n 1) (window "W" (button "B" #:action (set! n 2))))
  (check-says #rx"no element; to show it write [(]text \"Hello\"[)]" (window "W" (column "Hello"))))
(test-case "a definition of several names is looked at as one of a single name is"
  (check-says #rx"reads n once.*derived for each name" (state n 1) (define-values (a b) (values n 2)))
  (check-says #rx"reads n once.*derived for each name" (state n 1) (window "W" (define-values (a b) (values n 2)) (text (format "~a" a))))
  (check-says #rx"reads n once" (require racket/match) (state n '(1 2)) (match-define (list a b) n))
  (check-says #rx"match-define: this definition read state once.*state read: n" (require racket/match) (state n '(1 2)) (define (f) n) (match-define (list a b) (f)))
  (check-equal? (compiling '(state n 1) '(define-values (a b) (snapshot (values n 2))) '(define-values (f g) (values (lambda () n) 1))
                           '(unless (equal? (list a b g) '(1 2 1)) (error "wrong"))) ""))
(test-case "a definition that reads state through a function is told of when it runs"
  (check-says #rx"this definition read state once.*state read: n" (state n 1) (define (f) (* 2 n)) (define m (f)))
  (check-equal? (compiling '(state n 1) '(define (f) (* 2 n)) '(define m (snapshot (f))) '(define k (+ 1 2))) ""))

;; What is raised in something shown says where that is, though it was Rally that called it
(define-runtime-path faults "language-faults.rkt")
(test-case "an error in what is shown or derived says in which expression, at first and after a change"
  (define fault! (dynamic-require faults 'set-fault!))
  (define open (dynamic-require faults 'open-main-window))
  (define (opened how) (fault! how) (with-handlers ([exn:fail? exn-message]) (window-close! (open)) ""))
  (check-equal? (opened #f) "")
  (check-regexp-match #rx"^string-append: contract.*in the expression at: [^\n]*language-faults.rkt:18:11$" (opened 'text))
  (check-regexp-match #rx"in the expression at: [^\n]*language-faults.rkt:14:15$" (opened 'derived))
  (check-regexp-match #rx"in the expression at: [^\n]*language-faults.rkt:19:10$" (opened 'branch))
  (check-regexp-match #rx"in the expression at: [^\n]*language-faults.rkt:20:25$" (opened 'option))
  (check-regexp-match #rx"set by something that is being shown.*in the expression at: [^\n]*language-faults.rkt:21:27$" (opened 'set))
  (fault! #f)
  (in-a-window (w (open))
    (define heard (make-log-receiver (current-logger) 'error 'rally))
    (fault! 'text)
    (check-regexp-match #rx"callback failed: string-append.*in the expression at: [^\n]*language-faults.rkt:18:11" (vector-ref (sync/timeout 0 heard) 1))))

;; What stands in a branch has no right value once the branch is over, and doesn't hear of the change that ends it
(module branches "../rally/language.rkt"
  (provide open problem xs words open-item)
  (state problem "wrong")
  (state xs '("a" "b" "c"))
  (derived words (and problem (string-append problem "!")))
  (part (said p) (derived twice (string-append p p)) (text twice))
  (define open-item (lambda (v) (set! problem v)))
  (window (open) "Branches"
    (column
      (when problem (text problem))
      (if words (text (string-upcase words)) (text "fine"))
      (when problem (column (when (string=? problem "wrong") (text (string-append problem "?"))) (said problem)))
      (let ([n (length xs)]) (column (text (format "~a ~a" n (list-ref xs (sub1 n))))))
      (button "Right" #:action (lambda () (set! problem #f) (set! xs '("z"))))
      (button "Wrong" #:action (lambda () (set! problem "bad") (set! xs '("p" "q")))))))
(require (prefix-in b: (submod "." branches)))
(test-case "what stands in a branch doesn't hear of the change that ends it"
  (define w (b:open))
  (define (labels) (map (lambda (h) (accessibility-node-name (handle-node h))) (find-all w #:role 'label)))
  (check-equal? (labels) '("wrong" "WRONG!" "wrong?" "wrongwrong" "3 c"))
  (click! (find w #:role 'button #:name "Right"))
  (check-equal? (labels) '("fine" "1 z"))
  (click! (find w #:role 'button #:name "Wrong"))
  (check-equal? (labels) '("bad" "BAD!" "badbad" "2 q")))

;; Several elements that change together stand as the container has its children
(module several-children "../rally/language.rkt"
  (provide lines)
  (state n 2)
  (window (lines) "Lines"
    (column
      (row #:gap 10 (text "Go") (for/list ([i n]) (text (format "r~a" i) #:width 20)))
      (button "More" #:action (lambda () (set! n (add1 n)))))))
(require (prefix-in s: (submod "." several-children)))
(test-case "several children that follow state stand in a row as the row's own do"
  (define w (s:lines))
  (define (places) (for/list ([h (find-all w #:role 'label #:name #rx"^r")]) (define b (element-bounds (handle-element h))) (list (rect-x b) (rect-y b))))
  (check-equal? (places) '((0 0) (30 0)))
  (click! (find w #:role 'button #:name "More"))
  (check-equal? (places) '((0 0) (30 0) (60 0))))

(define-runtime-path loan "../rally-demo/language/loan.rkt")
(module starts-by-itself "../rally/language.rkt"
  (module configure-runtime racket/base (display "mine"))
  (window "Own" (text "Hello")))
(test-case "a program has rally/startup before the rest is read, unless it says itself what comes first"
  (check-true (starts-with-startup? loan))
  (check-equal? (with-output-to-string (lambda () (dynamic-require (module-path-index-join '(submod "." starts-by-itself configure-runtime) (variable-reference->module-path-index (#%variable-reference))) #f))) "mine"))

(module faces "../rally/language.rkt"
  (provide show! open-main-window)
  (state shown 0)
  (define (show! n) (set! shown n))
  (state problem #f)
  (define (face n)
    (column #:key n (when problem (text "wrong")) (when (even? shown) (text "even")) (when (odd? shown) (text "odd")) (button (format "Face ~a" n) #:action void)))
  (window "Faces" (column (face shown))))
(require (prefix-in faces: 'faces))
(test-case "what was shown before is let go, however often the place changes"
  (in-a-window (w (faces:open-main-window))
    (define olds
      (for/list ([n 12])
        (faces:show! n) (run-host-step!)
        (make-weak-box (handle-element (find w #:role 'button #:name (format "Face ~a" n))))))
    (collect-garbage) (collect-garbage)
    (check-true (<= (length (filter weak-box-value olds)) 2) "the one that shows, and perhaps the last")))

(module derived-shown "../rally/language.rkt"
  (state n 1)
  (derived words (format "n is ~a" n))
  (window "Read only"
    (column (text-area words #:name "Words" #:read-only? #t) (button "More" #:action (lambda () (set! n (add1 n)))))))
(require (prefix-in derived-shown: 'derived-shown))
(test-case "a control that is only read shows a derived value and follows it"
  (in-a-window (w (derived-shown:open-main-window))
    (define (shown) (accessibility-node-read-text (handle-node (find w #:role 'text-input #:name "Words"))))
    (check-equal? (shown) "n is 1")
    (press! w "More")
    (check-equal? (shown) "n is 2")))
