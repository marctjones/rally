#lang racket/base
;; The text view's scroll bar says how much of the text is above what shows, in pixels (rally #467), for any mix of short and wrapped
;; lines, headings and tables, and goes on doing so through edits. The heights behind it have a test of their own,
;; rally-text-heights-test.rkt.
(require rackunit racket/list racket/string "../rally/private/base/text-lib.rkt" "../rally/private/base/rich-text.rkt" "../rally/private/drawing/text-style.rkt"
         "../rally/private/elements/text-view.rkt" "../rally/private/host/headless.rkt" "../rally/private/mechanisms/text-view-state.rkt" "../rally/private/runtime/root.rkt" "../rally/private/runtime/display-list.rkt"
         "../rally/private/theme/default.rkt" "../rally/private/tree/element-author.rkt" "../rally/private/mechanisms/input.rkt" "../rally/private/tree/text-decoration.rkt")

(define-values (width height) (values 300 200))
(define (show el) (define hl (make-headless el #:width width #:height height #:theme light-theme)) (root-focus! (headless-root hl) el) (headless-frame! hl) hl)
(define (pointer! hl type x y) (root-pointer! (headless-root hl) type x y) (headless-frame! hl))
;; Time goes by until nothing is due. -> how many times something was
(define (rest! hl)
  (define r (headless-root hl))
  (let loop ([n 0])
    (define at (root-next-deadline r))
    (cond [(> n 5000) (fail "it never rests")]
          [at (root-tick! r at) (headless-frame! hl) (loop (add1 n))]
          [else n])))
;; the thumb as drawn, (cons top bottom), or #f
(define (thumb el)
  (let find ([ops (element-kept-display-list el)])
    (for/or ([op (in-list ops)] #:when (pair? op))
      (if (and (eq? (car op) 'fill-rounded-rect) (= (list-ref op 4) 4)) (cons (list-ref op 3) (+ (list-ref op 3) (list-ref op 5))) (find op)))))
(define (top el) (car (thumb el)))
(define (place el) (define s (text-view-state-of el)) (cons (text-view-state-top s) (text-view-state-offset s)))
(define (wheel! hl notches) (root-pointer! (headless-root hl) 'wheel 50 50 #:dy notches) (headless-frame! hl))

;; Paragraphs that get longer and shorter, with a heading here and there and a table whose rows are higher than its lines tell.
(define words '#("lorem" "ipsum" "dolor" "sit" "amet" "consectetur" "adipiscing"))
(define (paragraph i) (string-join (for/list ([j (add1 (modulo (* i i 7) 60))]) (vector-ref words (modulo (+ i j) 7))) " "))
(define plain (string-join (for/list ([i 300]) (paragraph i)) "\n"))
(define (with-table)
  (define d (text-document plain #:extensions (list (rich-text-extension))))
  (define at (rope-line->offset (editor-state-text d) 40))
  (define-values (change _sel) (insert-table (state-rich-text d) at (table-text (for/list ([i 60]) (list (paragraph i) "b")))))
  (define-values (new _tr) (state-dispatch/filtered d (rich-text-transaction d change)))
  new)
(define (headings d)
  (define t (editor-state-text d))
  (decoration-set (for/list ([i (in-range 1 (rope-line-count t) 25)] #:unless (= (rope-line->offset t i) (rope-line-end t i))) (style-range (rope-line->offset t i) (rope-line-end t i) (text-style #:size 2)))))

;; Notch by notch from the text's start to its end: as the content goes the same way each time, so does the thumb. -> how many notches
(define (check-even el hl say)
  (define-values (tops _place)
    (let loop ([tops (list (top el))] [was (place el)])
      (wheel! hl 20)
      (if (equal? (place el) was) (values (reverse tops) was) (loop (cons (top el) tops) (place el)))))
  (define n (sub1 (length tops)))
  (check-true (> n 5) say)
  ;; it is drawn in half pixels. The last notch is what was left
  (define step (/ (- (list-ref tops (sub1 n)) (first tops)) (sub1 n)))
  (for ([t (drop-right tops 1)] [i (in-naturals)]) (check-= t (+ (first tops) (* i step)) 0.51 say))
  (check-true (<= 0 (- (last tops) (list-ref tops (sub1 n))) (+ step 0.51)) say)
  (check-= (cdr (thumb el)) (- height 2) 0.51 say)
  n)

(test-case "once the view has rested, the thumb goes as the content does, whatever its lines are"
  (for ([d (list (text-document plain) (with-table))] [what '("plain" "with a table")])
    (define el (text-view d #:decorations (headings d)))
    (define hl (show el))
    (check-= (top el) 2 0.01)
    (define guessed (thumb el))
    (check-true (positive? (rest! hl)) "it had not measured all of it")
    (check-true (< 1/2 (/ (- (cdr guessed) (car guessed)) (- (cdr (thumb el)) (car (thumb el)))) 2) "the guess was near")
    (check-even el hl what)
    (check-equal? (rest! hl) 0 "all is known, so there is nothing more to do")))

(test-case "it stays so through edits, at one place, at two far apart, and of a program's; and through undo"
  (define d (with-table))
  (define el (text-view d #:decorations '()))
  (define hl (show el))
  (rest! hl)
  (define (check-after! say)
    (headless-frame! hl) (rest! hl)
    (text-view-scroll-to! el 0) (headless-frame! hl)
    (check-even el hl say)
    ;; and as a view that has just opened on this text has it
    (define other (text-view (text-view-document el)))
    (define hl2 (show other))
    (rest! hl2) (text-view-scroll-to! el 0) (headless-frame! hl)
    (check-= (cdr (thumb el)) (cdr (thumb other)) 0 say))
  (define (length-now) (editor-state-length (text-view-document el)))
  (text-view-select! el 0 (quotient (length-now) 2))
  (headless-key! hl 'delete) (check-after! "half of it deleted")
  (headless-key! hl #\z #:mods (list (shortcut-mod))) (check-after! "and back")
  (text-view-set-selection! el (make-selection (list (sel-range 0 0) (sel-range (length-now) (length-now))) 0))
  (for ([_ 5]) (headless-key! hl 'enter)) (check-after! "line breaks at both ends")
  (text-view-dispatch! el (make-transaction (text-view-document el) #:changes (list (list 0 0 (string-append plain "\n"))))) (check-after! "as much again before it"))

(test-case "the thumb taken half way shows the middle of the text, counted in its height"
  (define el (text-view (with-table)))
  (define hl (show el))
  (rest! hl)
  (define notches (check-even el hl "from start to end"))
  (define t (thumb el))
  (define middle (/ (+ (car t) (cdr t)) 2))
  (pointer! hl 'pointer-down 296 middle)
  (pointer! hl 'pointer-move 296 (/ height 2))
  (define there (place el))
  (pointer! hl 'pointer-up 296 (/ height 2))
  (check-= (/ (+ (car (thumb el)) (cdr (thumb el))) 2) (/ height 2) 1 "it stays where it was let go")
  (check-equal? (place el) there)
  (define left (let loop ([n 0]) (define was (place el)) (wheel! hl 20) (if (equal? was (place el)) n (loop (add1 n)))))
  (check-true (<= (abs (- left (/ notches 2))) 1) (format "~a of ~a notches were left" left notches)))

(test-case "a short text has its thumb right at once, and what it is held by is not taken for measuring"
  (define el (text-view (text-document (string-join (for/list ([i 40]) (paragraph (modulo i 4))) "\n"))))
  (define hl (show el))
  (check-equal? (rest! hl) 0)
  (check-even el hl "short")
  (define long (text-view (text-document plain)))
  (define hl2 (show long))
  (pointer! hl2 'pointer-down 296 190)
  (define one (place long))
  (headless-tick! hl2 5000)
  (check-not-equal? (place long) one "a press held beside the thumb goes on")
  (pointer! hl2 'pointer-up 296 190)
  (check-true (positive? (rest! hl2)) "and the measuring goes on when it is let go"))
