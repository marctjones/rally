#lang racket/base
;; What a word and a sentence are (rally #877, #764): Unicode's, with the dictionaries of the ICU that Skia carries, and the programmer's; and who
;; goes by them: the keys, a double click and the commands of a text view, a text field and a grid's cell.
(require rackunit racket/list racket/string racket/port racket/runtime-path racket/system compiler/find-exe
         "../rally/private/base/text-lib.rkt" "../rally/private/base/text-words.rkt" (submod "../rally/private/drawing/skia/text.rkt" cutting) "../rally/private/drawing/skia/breaks.rkt"
         "../rally/private/base/geom.rkt" "../rally/private/tree/element.rkt" "../rally/private/tree/keys.rkt" "../rally/private/mechanisms/input.rkt"
         "../rally/private/mechanisms/grid-source.rkt" "../rally/private/mechanisms/line-editing.rkt" "../rally/private/mechanisms/accessibility.rkt" "../rally/private/tree/semantics.rkt"
         "../rally/private/elements/text-field.rkt" "../rally/private/elements/text-view.rkt" "../rally/private/elements/grid-view.rkt"
         "../rally/private/mechanisms/text-view-state.rkt" "../rally/private/controls/data-grid.rkt"
         (only-in "../rally/private/elements/grid/state.rkt" draft-field) (only-in "../rally/private/elements/grid/editing.rkt" edit)
         "../rally/private/runtime/root.rkt" "../rally/private/host/headless.rkt" "../rally/private/theme/default.rkt")
(define-runtime-path words-module "../rally/private/base/text-words.rkt")
(define-runtime-path text-module "../rally/private/base/text-lib.rkt")
(define-runtime-path layout-module "../rally/private/drawing/text-layout.rkt")

(define (word s pos [rule 'unicode]) (define-values (a b) (word-range (string->rope s) pos rule)) (substring s a b))
(define (sentence s pos) (define-values (a b) (sentence-range (string->rope s) pos)) (substring s a b))
;; where the keys stop from one end of s to the other
(define (stops step s from to rule)
  (define t (string->rope s))
  (let loop ([p from]) (define q (step t p rule)) (if (= q to) (list q) (cons q (loop q)))))
(define (ends s [rule 'unicode]) (stops word-forward s 0 (string-length s) rule))
(define (starts s [rule 'unicode]) (stops word-back s (string-length s) 0 rule))
;; the words that the keys go over, each as text
(define (words s [rule 'unicode])
  (for/list ([from (in-list (reverse (starts s rule)))] #:do [(define-values (a b) (word-range (string->rope s) from rule))]) (substring s a b)))

(define chinese "我们今天去图书馆看书。") (define thai "สวัสดีครับผม") (define japanese "私は図書館で本を読みます")

;; ---- the words themselves ---------------------------------------------------------------------------

(test-case "Chinese, Thai and Japanese have words, though no spaces"
  (define-values (from to) (word-range (string->rope chinese) 3))
  (check-equal? (list from to) '(2 4))
  (check-equal? (word chinese 3) "今天")
  (check-equal? (words chinese) '("我们" "今天" "去" "图书" "馆" "看书"))
  (check-equal? (ends chinese) '(2 4 5 7 8 10 11))
  (check-equal? (starts chinese) '(8 7 5 4 2 0))
  (check-equal? (word chinese 10) "。")
  (check-equal? (word-forward (string->rope thai) 0) 6)
  (check-equal? (words thai) '("สวัสดี" "ครับ" "ผม"))
  (check-equal? (words japanese) '("私" "は" "図書館" "で" "本" "を" "読み" "ます")))

(test-case "Latin text: apostrophes, joined names, accents and numbers"
  (define s "don't stop snake_case, cafe\u0301 3.14")
  (check-equal? (words s) '("don't" "stop" "snake_case" "cafe\u0301" "3.14"))
  (check-equal? (ends s) '(5 10 21 28 33))
  (check-equal? (starts s) '(29 23 11 6 0))
  (check-equal? (words "It’s 1,234.5 euros") '("It’s" "1,234.5" "euros"))
  (check-equal? (words "foo.bar a-b") '("foo" "bar" "a" "b")))

(test-case "between words are spaces, or other characters, and a click takes a run of one or the other"
  (check-equal? (word "one   two" 4) "   ")
  (check-equal? (word "one \t two" 4) " \t ")
  (check-equal? (word "what?!... yes" 5) "?!...")
  (check-equal? (word "one two" 3) " " "the character after the place")
  (check-equal? (word "one two" 7) "two" "but at the line's end the one before it"))

(test-case "an emoji is no word, and is never parted"
  (define family "\U0001F468\u200D\U0001F469\u200D\U0001F467")
  (define s (string-append "hi " family " yes"))
  (check-equal? (word s 4) family)
  (check-equal? (ends s) (list 2 (string-length s)))
  (check-equal? (starts s) (list (- (string-length s) 3) 0)))

(test-case "a word stays in its line, and the keys go on into the next"
  (define s "one\n\n  ...\r\ntwo\n")
  (check-equal? (ends s) (list 3 15 16))
  (check-equal? (starts s) '(12 0))
  (define-values (a b) (word-range (string->rope s) 4))
  (check-equal? (list a b) '(4 4) "an empty line has none")
  (check-equal? (word s 3) "one")
  (check-equal? (word s 7) "..."))

(test-case "in plain text with spaces both rules stop at the same places"
  (define pieces '("word" " " "two" "  " "\n" ", " "a" "42" "! " "\n\n" "Élan" "it's"))
  (for ([seed 40])
    (random-seed seed)
    (define s (string-append* (for/list ([_ 30]) (string-append (list-ref pieces (random (length pieces))) " "))))
    (with-check-info (['text s])
      (check-equal? (ends s) (ends s 'programmer))
      (check-equal? (starts s) (starts s 'programmer))
      (for ([p (in-range 0 (add1 (string-length s)))]) (check-equal? (word s p) (word s p 'programmer))))))

(test-case "the programmer's word is what 0.81 had"
  (define s "don't stop snake_case, cafe\u0301 3.14")
  (check-equal? (ends s 'programmer) '(5 10 21 28 30 33))
  (check-equal? (starts s 'programmer) '(31 29 23 11 6 0))
  (check-equal? (word chinese 3 'programmer) "我们今天去图书馆看书")
  (check-equal? (ends thai 'programmer) '(12))
  (check-equal? (word "It’s" 0 'programmer) "It"))

(test-case "a program can say itself which characters are of a word"
  (define (lisp? c) (not (or (char-whitespace? c) (memv c '(#\( #\))))))
  (check-equal? (word "(set-x! a)" 3 lisp?) "set-x!")
  (check-equal? (ends "(set-x! a)" lisp?) '(7 9 10)))

(test-case "a sentence, with the spaces after it"
  (define s "Dr. No came. He left.")
  (check-equal? (sentence s 14) "He left.")
  (check-equal? (sentence s 6) "No came. ")
  (check-equal? (sentence s 1) "Dr. " "the rules know no abbreviations")
  (check-equal? (sentence s (string-length s)) "He left.")
  (check-equal? (sentence "One. Two.\nThree." 6) "Two." "it ends with its line")
  (check-equal? (sentence "看书。你好。" 4) "你好。")
  (define-values (a b) (sentence-range (string->rope "a\n\nb") 2))
  (check-equal? (list a b) '(2 2)))

(test-case "a line is asked for once, and only the last few are kept"
  (define asked 0)
  (dynamic-wind
   (lambda () (set-text-breaks! (lambda (kind s) (set! asked (add1 asked)) (text-breaks kind s))))
   (lambda ()
     (define s (string-append* (for/list ([_ 200]) chinese)))
     (define t (string->rope s))
     (for ([p '(3 3 900)]) (word-range t p))
     (word-forward t 100) (word-back t 100)
     (word-range (string->rope (string-append s "")) 7)
     (check-equal? asked 1)
     (for ([i 8]) (word-range (string->rope (format "line ~a" i)) 0))
     (word-range t 3)
     (check-equal? asked 10 "after eight others it is asked again"))
   (lambda () (set-text-breaks! text-breaks))))

(test-case "a line can end where the library says, and a long text is cut there"
  (check-equal? (text-breaks 'line "one two-three 今天") (vector 0 4 8 14 15 16))
  (define many (string-append* (for/list ([_ 100]) chinese)))
  (check-equal? (cut-before many 994) 994 "between two ideographs, though there is no space")
  (check-equal? (cut-before many 1000) 999 "not before a full stop")
  (check-equal? (cut-before many 990) 990)
  (define spaced (string-append* (for/list ([_ 100]) "one two ")))
  (check-equal? (cut-before spaced 700) 700)
  (check-equal? (cut-before spaced 702) 700)
  (check-equal? (cut-before (make-string 2000 #\a) 700) 700 "one long word is cut all the same"))

(test-case "without the library a word is the programmer's, and a sentence its line"
  (define out (open-output-string))
  (define env (environment-variables-copy (current-environment-variables)))
  (environment-variables-set! env #"RALLY_SKIA_LIB" #"/there/is/no/such/library")
  (define (file p) `(file ,(path->string (simplify-path p))))
  (define program
    `(begin
       (dynamic-require ',(file layout-module) #f)
       (define rope (dynamic-require ',(file text-module) 'string->rope))
       (define (of name s pos) (call-with-values (lambda () ((dynamic-require ',(file words-module) name) (rope s) pos)) list))
       (write (list (of 'word-range ,chinese 3) (of 'word-forward "foo.bar" 0) (of 'word-back "3.14" 4) (of 'sentence-range "One. Two.\nx" 6)))))
  (check-true (parameterize ([current-environment-variables env] [current-output-port out] [current-input-port (open-input-string "")])
                (system* (find-exe) "-l" "racket/base" "-e" (format "~s" program))))
  (check-equal? (get-output-string out) "((0 10) (3) (2) (0 9))"))

;; ---- who goes by them ---------------------------------------------------------------------------------

(define word-key (if (eq? (shortcut-mod) 'meta) 'alt 'control))
(define (shown el) (define hl (make-headless el #:width 600 #:height 80 #:theme light-theme)) (root-focus! (headless-root hl) el) (headless-frame! hl) hl)
;; An editor of one text: what it is called, its element, its window, its text and its selection as (cons anchor caret).
(struct editor (name element host text selection))
(define (view-editor s . words)
  (define el (if (null? words) (text-view (text-document s)) (text-view (text-document s) #:words (car words))))
  (editor "view" el (shown el) (lambda () (editor-state-string (text-view-document el))) (lambda () (call-with-values (lambda () (text-view-selection el)) cons))))
(define (field-editor s . words)
  (define el (if (null? words) (text-field s) (text-field s #:words (car words))))
  (editor "field" el (shown el) (lambda () (text-field-text el))
          (lambda () (define c ((semantics-text-runs (element-semantics el)))) (cons (text-content-anchor c) (text-content-caret c)))))
(define (cell-editor s . words)
  (define source (grid-source #:rows (lambda () 1) #:columns (lambda () 1) #:cell (lambda (r c) s)))
  (define el (if (null? words) (grid-view #:source source #:headings? #f #:column-width 400 #:on-edit void)
                 (grid-view #:source source #:headings? #f #:column-width 400 #:on-edit void #:words (car words))))
  (define hl (shown el))
  (grid-view-begin-edit! el) (headless-frame! hl)
  (editor "cell" el hl (lambda () (grid-view-draft el))
          (lambda () (define st (draft-field (edit el))) (cons (field-anchor st) (field-caret st)))))
(define (key! e k . mods) (fire! (editor-element e) (make-key-event 'key-down k #:mods mods #:time 0)) (headless-frame! (editor-host e)))
(define (now e) ((editor-selection e)))
;; the pointer on the third character: where a caret is drawn there, and a little to the right
(define (double-click! e)
  (key! e 'home) (key! e 'right) (key! e 'right)
  (define at (root-caret-rect (headless-root (editor-host e))))
  (define-values (x y) (values (+ (rect-x at) 3) (+ (rect-y at) (/ (rect-h at) 2))))
  (for* ([clicks '(1 2)] [type '(pointer-down pointer-up)]) (root-pointer! (headless-root (editor-host e)) type x y #:clicks clicks))
  (headless-frame! (editor-host e)))

(test-case "the keys, a double click and deleting go by #:words, in a view, a field and a cell"
  (for ([make (list view-editor field-editor cell-editor)])
    (define e (make chinese))
    (with-check-info (['editor (editor-name e)])
      (key! e 'home) (key! e 'right word-key) (check-equal? (now e) '(2 . 2))
      (key! e 'right word-key 'shift) (check-equal? (now e) '(2 . 4))
      (key! e 'end) (key! e 'left word-key) (check-equal? (now e) '(8 . 8))
      (double-click! e) (check-equal? (now e) '(2 . 4))
      (key! e 'home) (key! e 'delete word-key) (check-equal? ((editor-text e)) "今天去图书馆看书。")
      (key! e 'end) (key! e 'backspace word-key) (check-equal? ((editor-text e)) "今天去图书馆")
      (define p (make chinese 'programmer))
      (key! p 'home) (key! p 'right word-key) (check-equal? (now p) '(10 . 10))
      (double-click! p) (check-equal? (now p) '(0 . 10))
      (key! p 'home) (key! p 'delete word-key) (check-equal? ((editor-text p)) "。")
      (define q (make "a-b c" (lambda (c) (not (char-whitespace? c)))))
      (key! q 'home) (key! q 'right word-key) (check-equal? (now q) '(3 . 3)))))

(test-case "a data grid's cell bar goes by the grid's"
  (define dg (data-grid #:source (vector-grid-source '(("a"))) #:on-edit void #:words 'programmer))
  (check-equal? (property (data-grid-cell-bar dg) 'words) 'programmer)
  (set-property! (data-grid-view dg) 'words 'unicode)
  (check-equal? (property (data-grid-cell-bar dg) 'words) 'unicode))

(test-case "another rule for a view that shows is used from the next key on"
  (define e (view-editor "foo.bar"))
  (key! e 'home) (key! e 'right word-key) (check-equal? (now e) '(3 . 3))
  (set-property! (editor-element e) 'words (lambda (c) (or (char-alphabetic? c) (char=? c #\.))))
  (key! e 'home) (key! e 'right word-key) (check-equal? (now e) '(7 . 7)))

(test-case "select-sentence takes the caret's sentence, or those of what is selected"
  (define el (text-view (text-document "One is. Two is. Three is.\nFour.")))
  (void (shown el))
  (define (from a b) (text-view-select! el a b) (text-view-run! el 'select-sentence) (call-with-values (lambda () (text-view-selection el)) cons))
  (check-equal? (from 10 10) '(8 . 16))
  (check-equal? (from 8 16) '(8 . 16) "again, the same")
  (check-equal? (from 18 10) '(8 . 25))
  (check-equal? (from 20 28) '(16 . 31))
  (define st (field-place (make-field-state "One is. Two is.") 10))
  (define (in-field #:obscured? [o? #f])
    (define-values (r _side) (field-command st 'select-sentence #:obscured? o?))
    (call-with-values (lambda () (field-range r)) cons))
  (check-equal? (in-field) '(8 . 15))
  (check-equal? (in-field #:obscured? #t) '(0 . 15) "a password's are not shown"))

(test-case "every place that has the caret's word, by the view's words"
  (define (all s pos . words)
    (define el (if (null? words) (text-view (text-document s)) (text-view (text-document s) #:words (car words))))
    (void (shown el))
    (text-view-select! el pos pos) (text-view-run! el 'select-all-matches)
    (define sel (text-view-state-selection (text-view-state-of el)))
    (cons (selection-main-index sel) (for/list ([r (in-list (selection-ranges sel))]) (cons (sel-range-from r) (sel-range-to r)))))
  (check-equal? (all "今天去图书馆，我们今天看书。" 10) '(1 (0 . 2) (9 . 11)))
  (check-equal? (all "cat concat cat.x" 1) '(0 (0 . 3) (11 . 14)))
  (check-equal? (all "a.b a a.b" 0 (lambda (c) (not (char-whitespace? c)))) '(0 (0 . 3) (6 . 9))))
