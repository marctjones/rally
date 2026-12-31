#lang racket/base
;; What a program hands to an element is called through the invoker (docs/DESIGN.md section 5): where it raises, or gives something
;; else, that is told with the element and the name, and the window goes on. A frame that is left early is made up for by the next one.
(void (putenv "RALLY_HOST" "headless"))
(require "temp.rkt" rackunit racket/list racket/string
         "../rally/main.rkt" "../rally/element.rkt" "../rally/dock.rkt" "../rally/editor.rkt" "../rally/objects.rkt"
         (except-in "../rally/test.rkt" text-run) (only-in "../rally/private/elements/object-question.rkt" object-question ring) (only-in "../rally/private/runtime/shown-objects.rkt" shown-object))

(define told '())        ; the newest first: (cons what-was-called message)
(define (telling thunk default i)
  (with-handlers ([exn:fail? (lambda (e) (set! told (cons (cons (invocation->string i) (exn-message e)) told)) default)]) (thunk)))
(define-syntax-rule (listening body ...) (begin (set! told '()) (parameterize ([current-invoker telling]) body ...)))
(define (check-told . rxs)
  (check-equal? (length told) (length rxs) (format "~s" told))
  (for ([t (reverse told)] [rx rxs]) (check-regexp-match rx (string-append (car t) " | " (cdr t)))))
(define (frames! hl) (for ([_ 3]) (headless-frame! hl)))
(define (shown? el) (positive? (rect-w (element-bounds el))))

(test-case "signal-view: a value whose #:make fails is told once, the child stays, and the next value shows"
  (listening
    (define page (signal 1))
    (define beside (text "Beside"))
    (define v (signal-view page (lambda (n) (if (= n 2) (error "no page 2") (text (format "Page ~a" n))))))
    (define hl (make-headless (column v beside)))
    (frames! hl)
    (define one (signal-view-child v))
    (signal-set! page 2)
    (set-property! beside 'text "Beside, and longer")
    (frames! hl)
    (check-told #rx"make of signal-view.*[|] no page 2")
    (check-eq? (signal-view-child v) one)
    (define wide (rect-w (element-bounds beside)))
    (check-true (shown? beside))
    (signal-set! page 3)
    (frames! hl)
    (check-equal? (property (signal-view-child v) 'text) "Page 3")
    (check-told #rx"no page 2")))

(test-case "signal-view: with no child yet it shows nothing, and what is no element is told too"
  (listening
    (define page (signal 'bad))
    (define v (signal-view page (lambda (p) (if (eq? p 'bad) 5 (text "Good"))) #:keep? #t))
    (define beside (text "Beside"))
    (define hl (make-headless (column #:align 'start v beside)))
    (frames! hl)
    (check-told #rx"make of signal-view.*element")
    (check-equal? (rect-w (element-bounds v)) 0)
    (check-true (shown? beside))
    (signal-set! page 'good) (frames! hl)
    (check-equal? (property (signal-view-child v) 'text) "Good")))

(test-case "the dock: a tab has its plain title and a pane is empty where the program's procedure fails"
  (listening
    (define d (dock #:layout (dock-layout (dock-tabs '(notes)))
                    #:tab (lambda (_) (error "no tab")) #:pane (lambda (_) (error "no pane"))))
    (define beside (text "Beside"))
    (define hl (make-headless (column beside (column #:grow 1 d)) #:width 400 #:height 300))
    (frames! hl)
    (check-equal? (sort (map cdr told) string<?) '("no pane" "no tab"))
    (check-true (and (findf (lambda (e) (equal? (property e 'title) "notes")) (filter dock-tab? (element-descendants d))) #t))
    (check-true (shown? beside))))

(test-case "the question for a thing: what chooses and what cancels"
  (listening
    (define q (object-question #:choose (lambda (_) (error "no choosing")) #:cancel (lambda () (error "no cancelling")) (ring) (text "Which?")))
    (set-property! q 'marks (list (shown-object 'a "A" (rect 10 100 50 20))))
    (set-property! q 'on 0)
    (define hl (make-headless q))
    (frames! hl)
    (root-focus! (headless-root hl) q)
    (headless-key! hl 'enter) (headless-click! hl 20 110) (headless-key! hl 'escape)
    (check-told #rx"choose of object-question.*no choosing" #rx"no choosing" #rx"cancel of object-question.*no cancelling")
    (check-eq? (root-focused (headless-root hl)) q)))

(test-case "a list's rows: the row whose #:row fails is empty, the others show, and it is asked once"
  (listening
    (define items (signal '("a" "bad" "c")))
    (define l (list-view #:grow 1 #:source (signal-map (lambda (l) (list-source l)) items)
                         #:row (lambda (s _) (if (equal? s "bad") (error "no row") (text s)))))
    (define hl (make-headless l))
    (frames! hl)
    (check-told #rx"row of list-view.*no row")
    (check-equal? (map (lambda (e) (property e 'text)) (filter text? (element-descendants l))) '("a" "c"))))

(test-case "a text field: format, parse and validate"
  (listening
    (define f (text-field 5 #:format (lambda (_) (error "no format"))))
    (define p (text-field "" #:parse (lambda (s) (error "no parse"))))
    (define v (text-field "" #:validate (lambda (s) (and (string=? s "x") (error "no check")))))
    (define hl (make-headless (column f p v)))
    (frames! hl)
    (check-equal? (text-field-text f) "5")
    (root-focus! (headless-root hl) p) (headless-key! hl #\x) (frames! hl)
    (check-equal? (text-field-text p) "x")
    (check-equal? (text-field-check! p) "This is not a right value")
    (root-focus! (headless-root hl) v) (headless-key! hl #\x) (frames! hl)
    (check-equal? (text-field-check! v) "This is not a right value")
    (for ([m '("no format" "no parse" "no check")]) (check-not-false (member m (map cdr told)) m))))

(test-case "a slider's words, what is drawn over a text, what floats beside it, and a theme"
  (listening
    (define s (slider #:value 3 #:max 5 #:format (lambda (_) (error "no words"))))
    (define t (text-view (text-document "Some words") #:overlay (lambda (g where) (error "no overlay")) #:height 60))
    (define c (column #:theme (lambda () (error "no theme")) (text "In it")))
    (define hl (make-headless (column s t c)))
    (frames! hl)
    (check-not-false (accessibility-tree s))
    (for ([m '("no words" "no overlay" "no theme")]) (check-not-false (member m (map cdr told)) m))
    (check-true (shown? (first (element-children c))))))

;; ---- a frame that is left early ------------------------------------------------------------------------

(define fails? #f)
(define-element shaky
  #:layout (lambda (el c) (when fails? (error "no layout")) (size 40 20)))
(define-element shaky-after
  #:layout (lambda (el c) (element-after-layout! el (lambda () (error "not after"))) (size 40 20)))

(test-case "a frame left by a raise is laid out again at the next, also below a relayout boundary"
  (for ([around (list values (lambda (el) (scroll-area el)))])
    (define el (shaky))
    (define label (text "Short"))
    (define hl (make-headless (column #:align 'start label (column #:height 100 #:align 'start (around el)))))
    (headless-frame! hl)
    (set! fails? #t)
    (invalidate! el '(measure))
    (set-property! label 'text "A much longer text")
    (define was (rect-w (element-bounds label)))
    (parameterize ([current-invoker direct-invoker])
      (check-exn #rx"no layout" (lambda () (headless-frame! hl))))
    (set! fails? #f)
    (headless-frame! hl)
    (check-true (> (rect-w (element-bounds label)) was))
    (check-true (shown? el))
    (check-false (root-needs-frame? (headless-root hl)))))

(test-case "what a program's own type does after layout is its code too"
  (listening
    (define beside (text "Beside"))
    (define hl (make-headless (column #:align 'start (shaky-after) beside)))
    (frames! hl)
    (check-regexp-match #rx"after-layout of shaky-after" (car (last told)))
    (check-true (shown? beside))))
