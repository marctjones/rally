#lang racket/base
;; What the editors of text do alike (#469): the text field, the text view and a grid's cell editor. A text of one line is edited in each of them by the
;; same keys, input methods and clicks, and is to be the same text with the same selection after every one.
(require rackunit racket/list racket/string
         "../rally/private/base/geom.rkt" "../rally/private/base/text-lib.rkt" "../rally/private/mechanisms/line-editing.rkt" "../rally/private/mechanisms/input.rkt"
         "../rally/private/mechanisms/grid-source.rkt" "../rally/private/mechanisms/text-view-state.rkt" "../rally/private/tree/keys.rkt" "../rally/private/tree/clipboard.rkt"
         "../rally/private/tree/element.rkt" "../rally/private/tree/semantics.rkt" "../rally/private/mechanisms/accessibility.rkt" "../rally/private/runtime/root.rkt" "../rally/private/drawing/text-layout.rkt"
         "../rally/private/elements/text-field.rkt" "../rally/private/elements/text-view.rkt" "../rally/private/elements/grid-view.rkt"
         (only-in "../rally/private/elements/grid/state.rkt" draft-field) (only-in "../rally/private/elements/grid/editing.rkt" edit)
         "../rally/private/host/headless.rkt" "../rally/private/theme/default.rkt")

;; An editor of one text: what it is called, its element, its window, its text and its selection as (cons anchor caret).
(struct editor (name element host text selection))
(define (window el) (define hl (make-headless el #:width 900 #:height 60 #:theme light-theme)) (root-focus! (headless-root hl) el) (headless-frame! hl) hl)
(define (field-editor s)
  (define el (text-field s))
  (define hl (window el))
  (editor "field" el hl (lambda () (text-field-text el))
          (lambda () (define c ((semantics-text-runs (element-semantics el)))) (cons (text-content-anchor c) (text-content-caret c)))))
(define (view-editor s)
  (define el (text-view (text-document s) #:wrap? #f))
  (define hl (window el))
  (editor "view" el hl (lambda () (editor-state-string (text-view-document el))) (lambda () (call-with-values (lambda () (text-view-selection el)) cons))))
(define (cell-editor s)
  (define el (grid-view #:source (grid-source #:rows (lambda () 1) #:columns (lambda () 1) #:cell (lambda (r c) s)) #:on-edit void))
  (define hl (window el))
  (grid-view-begin-edit! el)
  (editor "cell" el hl (lambda () (grid-view-draft el))
          (lambda () (define st (draft-field (edit el))) (cons (field-anchor st) (field-caret st)))))
(define editors (list field-editor view-editor cell-editor))

;; Time is told, and goes on as a test says: what is typed within half a second is one step for Undo.
(define now (make-parameter 0))
(define (key! e k . mods) (fire! (editor-element e) (make-key-event 'key-down k #:mods mods #:time (now))) (headless-frame! (editor-host e)))
(define (type! e s) (for ([c (in-string s)]) (key! e c)))
(define (ime! e type s [start 0] [n 0]) (fire! (editor-element e) (make-text-event type s #:start start #:length n #:time (now))) (headless-frame! (editor-host e)))
(define (place! e anchor caret)
  (key! e 'home) (for ([_ anchor]) (key! e 'right)) (for ([_ (abs (- caret anchor))]) (key! e (if (< caret anchor) 'left 'right) 'shift)))
(define word (if (eq? (shortcut-mod) 'meta) 'alt 'control))
(define (undo! e) (key! e #\z (shortcut-mod)))
(define (redo! e) (key! e #\z (shortcut-mod) 'shift))
(define (now-in e) (cons ((editor-text e)) ((editor-selection e))))
(define (clip-text) (define got #f) (request-clipboard '(text) (lambda (form s) (set! got s))) got)

(define-syntax-rule (in-each (e s) body ...)
  (for ([make (in-list editors)]) (define e (make s)) (with-check-info (['editor (editor-name e)]) body ...)))

(test-case "a word is the same to the keys, in every editor"
  (define s "don't stop snake_case, caf\u0065\u0301 3.14")
  (in-each (e s)
    (key! e 'home)
    (check-equal? (for/list ([_ 7]) (key! e 'right word) (cdr ((editor-selection e)))) '(5 10 21 28 30 33 33))
    (check-equal? (for/list ([_ 7]) (key! e 'left word) (cdr ((editor-selection e)))) '(31 29 23 11 6 0 0))
    (key! e 'end) (for ([_ 4]) (key! e 'backspace word))
    (check-equal? ((editor-text e)) "don't stop ")
    (key! e 'home) (key! e 'delete word)
    (check-equal? ((editor-text e)) " stop ")))

(test-case "typing takes the place of the selection, and the keys that delete take it"
  (in-each (e "one two three")
    (place! e 4 7) (type! e "2") (check-equal? (now-in e) '("one 2 three" 5 . 5))
    (place! e 5 4) (key! e 'backspace) (check-equal? (now-in e) '("one  three" 4 . 4))
    (place! e 0 3) (key! e 'delete word) (check-equal? (now-in e) '("  three" 0 . 0))
    (key! e 'backspace) (key! e 'backspace word) (check-equal? (now-in e) '("  three" 0 . 0) "nothing before the start")
    (key! e 'end) (key! e 'delete) (key! e 'delete word) (check-equal? (now-in e) '("  three" 7 . 7) "nor after the end")))

(test-case "without Shift an arrow goes to the selection's end on its side; Up and Down go to the line's ends"
  (in-each (e "abcdef")
    (place! e 4 2) (key! e 'left) (check-equal? ((editor-selection e)) '(2 . 2))
    (place! e 4 2) (key! e 'right) (check-equal? ((editor-selection e)) '(4 . 4))
    (place! e 2 4) (key! e 'up) (check-equal? ((editor-selection e)) '(0 . 0))
    (key! e 'down) (check-equal? ((editor-selection e)) '(6 . 6))
    (key! e 'up 'shift) (check-equal? ((editor-selection e)) '(6 . 0))
    (key! e 'down 'shift) (check-equal? ((editor-selection e)) '(6 . 6))
    (key! e #\a (shortcut-mod)) (check-equal? ((editor-selection e)) '(0 . 6))))

(test-case "Undo: what is typed at one go is a step, and brings back the selection it took"
  (in-each (e "one two")
    (place! e 4 7)
    (parameterize ([now 1000]) (type! e "ab"))
    (parameterize ([now 1200]) (type! e "c"))
    (parameterize ([now 2000]) (type! e "d"))
    (parameterize ([now 2100]) (key! e 'backspace) (key! e 'backspace))
    (check-equal? ((editor-text e)) "one ab")
    (undo! e) (check-equal? (now-in e) '("one abcd" 8 . 8))
    (undo! e) (check-equal? (now-in e) '("one abc" 7 . 7))
    (undo! e) (check-equal? (now-in e) '("one two" 4 . 7))
    (undo! e) (check-equal? (now-in e) '("one two" 4 . 7) "nothing is left to undo")
    (for ([_ 5]) (redo! e)) (check-equal? (now-in e) '("one ab" 6 . 6))))

(test-case "the clipboard: with nothing selected it stays, a paste takes the place of the selection and is a step of its own"
  (in-each (e "one two")
    (set-clipboard! (clip (as-text "kept")))
    (place! e 3 3) (key! e #\c (shortcut-mod)) (key! e #\x (shortcut-mod)) (check-equal? (clip-text) "kept")
    (place! e 0 3) (key! e #\c (shortcut-mod)) (check-equal? (clip-text) "one") (check-equal? (now-in e) '("one two" 0 . 3))
    (key! e 'end) (key! e #\v (shortcut-mod)) (type! e "!") (check-equal? (now-in e) '("one twoone!" 11 . 11))
    (undo! e) (undo! e) (check-equal? ((editor-text e)) "one two")
    (place! e 0 4) (key! e #\x (shortcut-mod)) (check-equal? (now-in e) '("two" 0 . 0)) (check-equal? (clip-text) "one ")))

(test-case "an input method's composition is no text until it is committed, and is one step"
  (in-each (e "one two")
    (place! e 0 3)
    (ime! e 'compose "\u306B" 1) (ime! e 'compose "\u306B\u307B" 2)
    (check-equal? (now-in e) '("one two" 0 . 3))
    (ime! e 'commit "\u65E5\u672C") (check-equal? (now-in e) '("\u65E5\u672C two" 2 . 2))
    (undo! e) (check-equal? (now-in e) '("one two" 0 . 3))
    (ime! e 'compose "x" 1) (ime! e 'compose "") (check-equal? (now-in e) '("one two" 0 . 3) "given up")))

(test-case "the caret in a composition is drawn at its selected part, and what follows it moves on"
  (define (at e) (rect-x (root-caret-rect (headless-root (editor-host e)))))
  (in-each (e "one two")
    (place! e 3 3)
    (define x (at e))
    (ime! e 'compose "mmm" 0) (define x0 (at e))
    (ime! e 'compose "mmm" 1) (define x1 (at e))
    (ime! e 'compose "mmm" 3) (define x3 (at e))
    (check-equal? x0 x) (check-true (< x0 x1 x3))
    (check-true (< (abs (- (- x3 x0) (* 3 (- x1 x0)))) 3))
    (ime! e 'commit "mmm") (check-equal? (at e) x3)))

(test-case "in visual order an arrow goes over one character, also over one that stands between two runs of the other direction"
  (parameterize ([current-caret-order 'visual])
    (in-each (e "ab \u05E9 1 \u05E9 cd")
      ;; the caret at 5, before the 1, is drawn on either side of it: before what is read next, and after what was read last
      (define (stops k) (for/list ([_ 11]) (key! e k) (cdr ((editor-selection e)))))
      (key! e 'home)
      (check-equal? (stops 'right) '(1 2 3 7 6 6 4 3 9 10 11))
      (check-equal? (stops 'left) '(10 9 8 4 5 5 7 8 2 1 0)))))

;; Keys drawn by lot, for a field, a view and a cell's editor alike.
(define words '#("don't" "snake_case" "caf\u0065\u0301" "3.14" "\u05E9\u05DC\u05D5\u05DD" " " "  " "-" "\U1F469\u200D\U1F467" "a" "'" "_"))
(define (some-word) (vector-ref words (random (vector-length words))))
(define (some-text) (string-append* (for/list ([_ (random 9)]) (some-word))))
(define (random-step)
  (define shift (if (zero? (random 2)) '(shift) '()))
  (define (keyed k . mods) (lambda (e) (apply key! e k (append mods shift))))
  (case (random 16)
    [(0 1 2) (define k (list-ref '(left right) (random 2))) (keyed k)]
    [(3 4) (define k (list-ref '(left right) (random 2))) (keyed k word)]
    [(5) (define k (list-ref '(home end up down) (random 4))) (keyed k)]
    [(6 7 8) (define s (some-word)) (lambda (e) (type! e s))]
    [(9) (lambda (e) (key! e 'backspace))] [(10) (lambda (e) (key! e 'delete))]
    [(11) (define k (list-ref '(backspace delete) (random 2))) (lambda (e) (key! e k word))]
    [(12) undo!] [(13) redo!]
    [(14) (define s (some-text)) (lambda (e) (ime! e 'compose s 0) (ime! e 'commit s))]
    [else (define k (list-ref '(#\a #\c #\x #\v) (random 4))) (define s (some-text))
          (lambda (e) (set-clipboard! (clip (as-text s))) (key! e k (shortcut-mod)))]))

(for ([order (in-list '(visual logical))])
  (test-case (format "after any keys the text and the selection are the same in each, the arrows going in ~a order" order)
    (define seed (add1 (random 1000000)))
    (with-check-info (['seed seed])
      (random-seed seed)
      (parameterize ([current-caret-order order])
        (for ([_ 12])
          (define s (some-text))
          (define all (for/list ([make (in-list editors)]) (make s)))
          (for ([e (in-list all)]) (key! e 'end))
          (for/fold ([steps '()] [time 0] #:result (void)) ([_ 40])
            (define step (random-step))
            (define t (+ time (if (zero? (random 4)) 1000 10)))
            (parameterize ([now t]) (for ([e (in-list all)]) (step e)))
            (define is (map now-in all))
            (for ([e (in-list (cdr all))] [i (in-list (cdr is))]) (check-equal? i (car is) (format "~a, from ~s" (editor-name e) s)))
            (values (cons step steps) t)))))))

(test-case "in a password an arrow and a deletion take a whole character, though a dot stands for each of its parts"
  (define s "a\U1F469\u200D\U0001F467b")
  (for ([order (in-list '(visual logical))])
    (parameterize ([current-caret-order order])
      (define el (text-field s #:obscured? #t)) (define hl (window el))
      (define (caret) (text-content-caret ((semantics-text-runs (element-semantics el)))))
      (headless-key! hl 'home)
      (check-equal? (for/list ([_ 4]) (headless-key! hl 'right) (caret)) '(1 4 5 5))
      (check-equal? (for/list ([_ 4]) (headless-key! hl 'left) (caret)) '(4 1 0 0))
      (headless-key! hl 'end) (headless-key! hl 'left) (headless-key! hl 'backspace)
      (check-equal? (text-field-text el) "ab"))))

(test-case "a second click selects a word, and a drag then goes by words, in either direction"
  (in-each (e "one snake_case don't end")
    (define el (editor-element e)) (define r (headless-root (editor-host e)))
    (place! e 0 0) (define x0 (rect-x (root-caret-rect r)))
    (define y (let ([c (root-caret-rect r)]) (+ (rect-y c) (/ (rect-h c) 2))))
    (define (x-of i) (place! e i i) (+ 1 (rect-x (root-caret-rect r))))
    (define xs (for/hash ([i '(1 8 16 22)]) (values i (x-of i))))
    (define (at type i [clicks 1]) (root-pointer! r type (hash-ref xs i) y #:clicks clicks) (headless-frame! (editor-host e)))
    (at 'pointer-down 8) (at 'pointer-up 8) (at 'pointer-down 8 2)
    (check-equal? ((editor-selection e)) '(4 . 14))
    (at 'pointer-move 16) (check-equal? ((editor-selection e)) '(4 . 20))
    (at 'pointer-move 1) (check-equal? ((editor-selection e)) '(14 . 0))
    (at 'pointer-up 1)))

(test-case "an arrow takes a selection's end on its side, by where it is drawn in text of both directions"
  (parameterize ([current-caret-order 'visual])
    (in-each (e "\u05E9\u05DC\u05D5\u05DD")
      (key! e #\a (shortcut-mod)) (key! e 'left) (check-equal? ((editor-selection e)) '(4 . 4))
      (key! e #\a (shortcut-mod)) (key! e 'right) (check-equal? ((editor-selection e)) '(0 . 0)))))
