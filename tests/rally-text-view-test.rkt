#lang racket/base
;; The text view (elements/text-view.rkt, text-view-state.rkt) on the headless host: typing, moving, selecting,
;; scrolling, two views of one text, an input method, folds, hints and the gutter (#123, #148).
(require rackunit racket/list racket/string racket/class racket/draw "../geom.rkt" "../text-lib.rkt" "../text-flow.rkt" "../text-layout.rkt"
         "../text-decoration.rkt" "../text-style.rkt" "../text-view-state.rkt" "../elements/text-view.rkt" "../element.rkt" "../layout.rkt"
         "../root.rkt" "../input.rkt" "../signal.rkt" "../semantics.rkt" "../accessibility.rkt" "../host/headless.rkt" "../theme/default.rkt")

(define (show el #:width [w 400] #:height [h 200])
  (define hl (make-headless el #:width w #:height h #:theme light-theme))
  (root-focus! (headless-root hl) el) (headless-frame! hl) hl)
(define (doc-string el) (editor-state-string (text-view-document el)))
(define (selection el) (call-with-values (lambda () (text-view-selection el)) cons))
(define (type! hl s) (for ([c (in-string s)]) (headless-key! hl (case c [(#\newline) 'enter] [(#\space) 'space] [else c]))))
(define (key! hl k . mods) (headless-key! hl k #:mods mods))
(define word-mod (if (eq? shortcut-mod 'meta) 'alt 'control))
(define (text-send! hl type s [start 0] [n 0]) (root-text-input! (headless-root hl) type s #:start start #:length n))
(define lines (string-join (for/list ([i 200]) (format "line ~a" i)) "\n"))

(test-case "typing, new lines, deleting, undo"
  (define heard '())
  (define el (text-view (text-document "") #:on-change (lambda (d tr) (set! heard (cons (editor-state-string d) heard)))))
  (define hl (show el))
  (type! hl "one two\nthree")
  (check-equal? (doc-string el) "one two\nthree")
  (check-equal? (car heard) "one two\nthree")
  (key! hl 'backspace)
  (key! hl 'backspace word-mod)
  (check-equal? (doc-string el) "one two\n")
  (key! hl 'left) (key! hl 'delete)
  (check-equal? (doc-string el) "one two")
  (for ([_ 9]) (key! hl #\z shortcut-mod))
  (check-equal? (doc-string el) "")
  (for ([_ 9]) (key! hl #\z shortcut-mod 'shift))
  (check-equal? (doc-string el) "one two"))

(test-case "moving by rows keeps the column, Shift extends, and the ends of the text stop it"
  (define el (text-view (text-document "a long first line\nab\nanother long line")))
  (define hl (show el))
  (text-view-select! el 10 10)
  (key! hl 'down) (check-equal? (selection el) '(20 . 20))
  (key! hl 'down) (check-true (<= 29 (cdr (selection el)) 33) "back to about where it was")
  (key! hl 'down) (check-equal? (selection el) '(38 . 38))
  (key! hl 'up 'shift) (check-equal? (selection el) '(38 . 20))
  (key! hl #\c shortcut-mod) (check-equal? ((current-clipboard)) "\nanother long line")
  (key! hl 'left) (check-equal? (selection el) '(20 . 20))
  (key! hl #\a shortcut-mod) (check-equal? (selection el) '(0 . 38))
  (key! hl #\x shortcut-mod) (check-equal? (doc-string el) "")
  (key! hl #\v shortcut-mod) (check-equal? (string-length (doc-string el)) 38))

(test-case "a composition is shown in place, is not in the text, and is committed as one edit"
  (define el (text-view (text-document "ab")))
  (define hl (show el))
  (text-view-select! el 1 1)
  (define (caret-x) (headless-paint-all! hl) (rect-x (root-caret-rect (headless-root hl))))
  (define x (caret-x))
  (text-send! hl 'compose "にほん" 3 0)
  (check-equal? (doc-string el) "ab")
  (check-true (> (caret-x) (+ x 20)))
  (text-send! hl 'commit "日本")
  (check-equal? (doc-string el) "a日本b")
  (check-equal? (selection el) '(3 . 3))
  (key! hl #\z shortcut-mod) (check-equal? (doc-string el) "ab"))

(test-case "the caret stays in sight, and the wheel scrolls to both ends and no further"
  (define el (text-view (text-document lines)))
  (define hl (show el))
  (define (top) (text-view-state-top (text-view-state-of el)))
  (define n (string-length lines))
  (define (caret-shown?) (headless-paint-all! hl)
    (define c (root-caret-rect (headless-root hl))) (and c (<= 0 (rect-y c)) (<= (+ (rect-y c) (rect-h c)) 200)))
  (text-view-run! el 'text-end) (check-true (caret-shown?)) (check-true (> (top) (* 9/10 n)))
  (define at-end (text-view-state-of el))
  (define (wheel! dy) (root-pointer! (headless-root hl) 'wheel 20 20 #:dy dy))
  (wheel! 10) (check-equal? (top) (text-view-state-top at-end))
  (for ([_ 200]) (wheel! -10)) (check-equal? (top) 0) (check-equal? (text-view-state-offset (text-view-state-of el)) 0)
  (check-equal? (cdr (selection el)) n "scrolling moves no caret")
  (type! hl "x") (check-true (caret-shown?) "typing brings it back")
  (for ([_ 60]) (key! hl 'up) (check-true (caret-shown?)))
  (for ([_ 60]) (key! hl 'page-down)) (check-equal? (cdr (selection el)) (add1 n)))

(test-case "clicks: a place, a word, a line; a drag extends by the unit it began with"
  (define el (text-view (text-document "alpha beta gamma\nsecond line")))
  (define hl (show el))
  (define (at pos) (define s (selection el)) (text-view-select! el pos pos) (headless-paint-all! hl)
    (define c (root-caret-rect (headless-root hl))) (values (+ (rect-x c) 1) (+ (rect-y c) 5)))
  (define (pointer! type pos clicks) (define-values (x y) (at pos))
    (root-pointer! (headless-root hl) type x y #:button 'left #:clicks clicks))
  (pointer! 'pointer-down 7 1) (pointer! 'pointer-up 7 1) (check-equal? (selection el) '(7 . 7))
  (pointer! 'pointer-down 7 2) (check-equal? (selection el) '(6 . 10))
  (pointer! 'pointer-move 13 2) (check-equal? (selection el) '(6 . 16))
  (pointer! 'pointer-move 2 2) (check-equal? (selection el) '(10 . 0)) (pointer! 'pointer-up 2 2)
  (pointer! 'pointer-down 7 3) (check-equal? (selection el) '(0 . 17)))

(test-case "two views of one signal: an edit in one moves the other's caret with its character"
  (define d (signal (text-document "one two three")))
  (define (view) (text-view d #:grow 1 #:on-change (lambda (new tr) (signal-set! d new))))
  (define a (view)) (define b (view))
  (define hl (make-headless (row a b) #:theme light-theme))
  (text-view-select! b 8 13)
  (root-focus! (headless-root hl) a) (headless-frame! hl)
  (type! hl "zero ")
  (check-equal? (doc-string b) "zero one two three")
  (check-equal? (selection b) '(13 . 18))
  (check-equal? (selection a) '(5 . 5)))

(test-case "a fold, a hint, three styles over a word and line numbers, in one view and not in the other"
  (define text "def f(x):\n  return x\nprint(f(1))")
  (define decorations
    (list (decoration-set (list (hide-range 9 20) (virtual-text 7 ": int" #:style 'hint)
                                (style-range 0 3 'keyword) (style-range 0 5 'match #:priority 1) (style-range 0 3 'strong #:priority 2)))
          (line-number-source)))
  (define plain (text-view (text-document text) #:grow 1))
  (define el (text-view (text-document text) #:decorations decorations #:gutter '((numbers . 3)) #:grow 1))
  (define hl (show (column plain el)))
  (define (runs v) (text-content-runs ((semantics-text-runs (element-semantics v)))))
  (check-equal? (map text-run-start (runs plain)) '(0 10 21))
  (check-equal? (map text-run-start (runs el)) '(0 21) "the fold keeps two lines on one row")
  (check-equal? (semantics-text (element-semantics el)) text "what is read is the text, not what is shown for it")
  (root-focus! (headless-root hl) el)
  (text-view-select! el 0 21) (key! hl #\c shortcut-mod)
  (check-equal? ((current-clipboard)) "def f(x):\n  return x\n" "and so is what is copied")
  ;; the fold and the hint move with an edit before the application has made new ones
  (text-view-select! el 0 0) (type! hl "# ")
  (check-equal? (map text-run-start (runs el)) '(0 23)))

(test-case "a click in the gutter names its column and line"
  (define got #f)
  (define el (text-view (text-document "a\nb\nc") #:gutter '((marks . 1) (numbers . 3)) #:on-gutter (lambda (c n) (set! got (cons c n)))))
  (define hl (show el))
  (headless-click! hl 40 30)
  (check-equal? got '(numbers . 2))
  (check-equal? (selection el) '(0 . 0)))

(test-case "read-only: the caret moves and nothing changes; a keymap of one's own"
  (define el (text-view (text-document "ab") #:read-only? #t))
  (define hl (show el))
  (type! hl "x") (key! hl 'delete) (key! hl #\a shortcut-mod)
  (check-equal? (doc-string el) "ab") (check-equal? (selection el) '(0 . 2))
  (define keyed (text-view (text-document "ab") #:keymap (hash-set default-text-keymap 'tab (lambda (c) (view-replace c "\t")))))
  (define hk (show keyed))
  (key! hk 'tab)
  (check-equal? (doc-string keyed) "\tab"))

(test-case "any keys, clicks and scrolling, with folds and hints: the places stay in the text and the caret in sight"
  (random-seed 123)
  (define (pick . xs) (list-ref xs (random (length xs))))
  (for ([_ 12])
    (define text (string-append* (for/list ([_ 60]) (pick "word " "\u05E9\u05DC " "\n" "\t" "\U0001F468\u200D\U0001F469 " "e\u0301" "a long run of words that wraps " "\r\n"))))
    (define n (string-length text))
    (define ds (for/list ([_ 6]) (define a (random n)) (define b (min n (+ a 1 (random 30))))
                 (pick (hide-range a b) (replace-range a b "...") (virtual-text a "a hint that is quite long") (style-range a b 'heading))))
    (define el (text-view (text-document text) #:wrap? (pick #t #t #f) #:decorations (list (decoration-set ds) (line-number-source)) #:gutter '((numbers . 3))))
    (define hl (show el #:width 160 #:height 90))
    (define (places) (cons (selection el) (editor-state-text (text-view-document el))))
    (for ([_ 60])
      (define before (places))
      (define scrolled?
        (case (random 9)
          [(0) (type! hl (pick "x" " " "\n")) #f]
          [(1 2 3) (key! hl (pick 'left 'right 'up 'down 'home 'end 'page-up 'page-down)) #f]
          [(4) (key! hl (pick 'left 'right 'up 'down 'page-down) 'shift) #f]
          [(5) (key! hl (pick 'backspace 'delete)) #f]
          [(6) (key! hl #\z shortcut-mod) #f]
          [(7) (headless-click! hl (random 160) (random 90)) #f]
          [else (root-pointer! (headless-root hl) 'wheel 20 20 #:dy (- (random 30) 15)) #t]))
      (define s (text-view-state-of el)) (define n (editor-state-length (text-view-document el)))
      (check-true (<= 0 (text-view-state-caret s) n)) (check-true (<= 0 (text-view-state-anchor s) n)) (check-true (<= 0 (text-view-state-top s) n))
      (headless-paint-all! hl)
      (define c (root-caret-rect (headless-root hl)))
      (unless (or scrolled? (equal? before (places))) (check-true (and c (<= -1 (rect-y c)) (<= (rect-y c) 90)) (format "~s ~s ~s" s (doc-string el) ds))))))
