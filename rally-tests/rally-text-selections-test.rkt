#lang racket/base
;; Several selections at once in a text view (rally #355), on the headless host: adding and dropping carets by key and
;; pointer, editing at each as one step of undo, the clipboard, an input method, and what a screen reader is told.
(require rackunit racket/list racket/string "../rally/private/base/geom.rkt" "../rally/private/base/text-lib.rkt" "../rally/private/mechanisms/text-view-state.rkt" "../rally/private/elements/text-view.rkt"
         "../rally/private/tree/element-author.rkt" "../rally/private/runtime/root.rkt" "../rally/private/mechanisms/input.rkt" (only-in "../rally/private/tree/clipboard.rkt" request-clipboard set-clipboard! [clip c:clip] [as-text c:as-text]) "../rally/private/tree/semantics.rkt" "../rally/private/mechanisms/accessibility.rkt" "../rally/private/host/headless.rkt" "../rally/private/theme/default.rkt")

(define (show el #:width [w 400] #:height [h 200])
  (define hl (make-headless el #:width w #:height h #:theme light-theme))
  (root-focus! (headless-root hl) el) (headless-frame! hl) hl)
(define (doc-string el) (editor-state-string (text-view-document el)))
(define (type! hl s) (for ([c (in-string s)]) (headless-key! hl (if (char=? c #\newline) 'enter c))))
(define (key! hl k . mods) (headless-key! hl k #:mods mods))
;; each range as (cons anchor caret), in the text's order
(define (ranges el)
  (for/list ([r (in-list (selection-ranges (text-view-state-selection (text-view-state-of el))))]) (cons (sel-range-anchor r) (sel-range-head r))))
(define (main el) (call-with-values (lambda () (text-view-selection el)) cons))
(define (carets el . ps) (text-view-set-selection! el (make-selection (map caret ps))))
;; the middle of the row at pos, in the window
(define (point el pos)
  (define r (text-view-position-rect el pos)) (define b (element-absolute-bounds el))
  (values (+ (rect-x b) (rect-x r)) (+ (rect-y b) (rect-y r) (/ (rect-h r) 2))))
(define (click-at! hl el pos . mods)
  (define-values (x y) (point el pos))
  (for ([what (in-list '(pointer-down pointer-up))]) (root-pointer! (headless-root hl) what x y #:mods mods))
  (headless-frame! hl))

(test-case "typing, deleting and Undo act at every caret, as one step"
  (define el (text-view (text-document "ab\nab\nab"))) (define hl (show el))
  (carets el 1 4 7)
  (type! hl "xy")
  (check-equal? (doc-string el) "axyb\naxyb\naxyb")
  (check-equal? (ranges el) '((3 . 3) (8 . 8) (13 . 13)))
  (key! hl 'backspace)
  (check-equal? (doc-string el) "axb\naxb\naxb")
  (text-view-run! el 'undo)
  (check-equal? (doc-string el) "axyb\naxyb\naxyb")
  (text-view-run! el 'undo)
  (check-equal? (doc-string el) "ab\nab\nab")
  (check-equal? (ranges el) '((1 . 1) (4 . 4) (7 . 7)) "Undo brings every caret back")
  (type! hl "\n")
  (check-equal? (doc-string el) "a\nb\na\nb\na\nb"))

(test-case "movements move every caret, Shift extends each, and carets that meet are one"
  (define el (text-view (text-document "one two\nthree four"))) (define hl (show el))
  (carets el 0 8)
  (key! hl 'right 'shift)
  (check-equal? (ranges el) '((0 . 1) (8 . 9)))
  (text-view-run! el 'row-end)
  (check-equal? (ranges el) '((7 . 7) (18 . 18)))
  (text-view-run! el 'text-start)
  (check-equal? (ranges el) '((0 . 0))))

(test-case "a caret above or below keeps to its x past a short row"
  (define el (text-view (text-document "abcdef\nab\nabcdef"))) (define hl (show el))
  (text-view-select! el 5 5)
  (text-view-run! el 'caret-below)
  (text-view-run! el 'caret-below)
  (check-equal? (ranges el) '((5 . 5) (9 . 9) (15 . 15)))
  (check-equal? (main el) '(15 . 15))
  (text-view-run! el 'caret-below)
  (check-equal? (length (ranges el)) 3 "there is no row further down")
  (key! hl 'escape)
  (check-equal? (ranges el) '((15 . 15)))
  (check-false (text-view-run! el 'one-selection) "with one, Escape is not the text's"))

(test-case "the next match, and all of them"
  (define el (text-view (text-document "cat dog cat concat"))) (define hl (show el))
  (text-view-select! el 9 9)
  (text-view-run! el 'select-next-match)
  (check-equal? (ranges el) '((8 . 11)))
  (text-view-run! el 'select-next-match)
  (check-equal? (main el) '(15 . 18))
  (text-view-run! el 'select-next-match)
  (check-equal? (ranges el) '((0 . 3) (8 . 11) (15 . 18)) "from the end on to the start")
  (text-view-run! el 'select-next-match)
  (check-equal? (length (ranges el)) 3)
  (text-view-select! el 1 1)
  (text-view-run! el 'select-all-matches)
  (check-equal? (ranges el) '((0 . 3) (8 . 11)) "from a caret, whole words")
  (type! hl "x")
  (check-equal? (doc-string el) "x dog x concat"))

(test-case "Alt with a click adds a caret and takes it away; a plain click leaves one"
  (define el (text-view (text-document "abcdef\nabcdef"))) (define hl (show el))
  (click-at! hl el 2)
  (click-at! hl el 9 'alt)
  (check-equal? (ranges el) '((2 . 2) (9 . 9)))
  (click-at! hl el 2 'alt)
  (check-equal? (ranges el) '((9 . 9)))
  (click-at! hl el 4 'alt)
  (click-at! hl el 1)
  (check-equal? (ranges el) '((1 . 1))))

(test-case "Shift with a click selects from where the selection began, to either side, and a drag goes on from there"
  (define el (text-view (text-document "alpha beta gamma\nsecond line"))) (define hl (show el))
  (click-at! hl el 8)
  (click-at! hl el 13 'shift)
  (check-equal? (ranges el) '((8 . 13)))
  (click-at! hl el 20 'shift)
  (check-equal? (ranges el) '((8 . 20)) "onto another line")
  (click-at! hl el 3 'shift)
  (check-equal? (ranges el) '((8 . 3)) "and to the other side")
  (define (pointer! what pos . mods)
    (define-values (x y) (point el pos))
    (root-pointer! (headless-root hl) what x y #:mods mods))
  (pointer! 'pointer-down 10 'shift) (pointer! 'pointer-move 15 'shift) (pointer! 'pointer-up 15 'shift)
  (check-equal? (ranges el) '((8 . 15)))
  (type! hl "X")
  (check-equal? (doc-string el) "alpha beXa\nsecond line"))

(test-case "Shift with a click leaves one selection of several, which goes on from the main one"
  (define el (text-view (text-document "abcdef\nabcdef\nabcdef"))) (define hl (show el))
  (carets el 2 9)
  (define from (car (main el)))
  (click-at! hl el 18 'shift)
  (check-equal? (ranges el) (list (cons from 18))))

(test-case "Alt and Shift select a rectangle from the caret"
  (define el (text-view (text-document "abcdef\na\nabcdef"))) (define hl (show el))
  (text-view-select! el 2 2)
  (headless-frame! hl)
  (click-at! hl el 13 'alt 'shift)
  (check-equal? (ranges el) '((2 . 4) (11 . 13)) "the short row has none")
  (check-equal? (main el) '(11 . 13)))

(test-case "Copy gives a line for each, and Paste gives each its line back"
  (define el (text-view (text-document "one two"))) (define hl (show el))
  (text-view-set-selection! el (make-selection (list (sel-range 0 3) (sel-range 4 7))))
  (text-view-run! el 'copy)
  (define got #f) (request-clipboard '(text) (lambda (form s) (set! got s)))
  (check-equal? got "one\ntwo")
  (text-view-run! el 'paste)
  (check-equal? (doc-string el) "one two")
  (set-clipboard! (c:clip (c:as-text "z")))
  (text-view-run! el 'paste)
  (check-equal? (doc-string el) "onez twoz" "with nothing selected, one line goes in at each"))

(test-case "an input method composes at the main caret and commits at each"
  (define el (text-view (text-document "ab ab"))) (define hl (show el))
  (carets el 1 4)
  (root-text-input! (headless-root hl) 'compose "n" #:start 1 #:length 0)
  (headless-frame! hl)
  (check-equal? (doc-string el) "ab ab")
  (check-equal? (length (ranges el)) 2)
  (root-text-input! (headless-root hl) 'commit "\u306b" #:start 0 #:length 0)
  (check-equal? (doc-string el) "a\u306bb a\u306bb"))

(test-case "a program's edit moves every range with its text"
  (define el (text-view (text-document "ab ab"))) (define hl (show el))
  (carets el 1 4)
  (text-view-dispatch! el (make-transaction (text-view-document el) #:changes '((0 0 "xx"))))
  (check-equal? (ranges el) '((3 . 3) (6 . 6))))

(define (flatten-nodes n) (cons n (append-map flatten-nodes (accessibility-node-children n))))
(test-case "a screen reader has the main selection, and is told how many there are"
  (define el (text-view (text-document "ab ab"))) (define hl (show el))
  (define (told) (filter values (for/list ([n (in-list (flatten-nodes (accessibility-root el)))]) (and (accessibility-node-live n) (accessibility-node-name n)))))
  (check-equal? (told) '())
  (text-view-set-selection! el (make-selection (list (caret 1) (sel-range 3 5)) 1))
  (headless-frame! hl)
  (check-equal? (told) '("2 selections"))
  (define c (accessibility-node-read-content (accessibility-root el)))
  (check-equal? (cons (text-content-anchor c) (text-content-caret c)) '(3 . 5)))

