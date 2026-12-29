#lang racket/base
;; Where the pages of a text start (page-layout.rkt, rally #436): what a page may not end in, and that after any edits the pages that were kept are
;; those that laying the text out afresh gives.
(require rackunit racket/list racket/string "random-text.rkt" "../rally/private/base/text-lib.rkt" "../rally/private/base/rich-text.rkt" "../rally/private/mechanisms/text-flow.rkt"
         "../rally/private/mechanisms/flow-heights.rkt" "../rally/private/mechanisms/page-layout.rkt" "../rally/private/mechanisms/placed-text.rkt" "../rally/private/tree/text-decoration.rkt" "../rally/private/tree/element.rkt" (only-in "../rally/private/elements/text.rkt" text-type))

(define (never) #f)
(define (all-pages h f room) (define p (make-paged h room)) (paged-measure! p f never) p)
(define (afresh f room) (all-pages (make-flow-heights f) f room))
(define (marks p) (for/list ([n (paged-count p)]) (call-with-values (lambda () (paged-mark p n)) list)))
;; the lines of letters that a page shows, as (list start its top its bottom), from the room's top; and as text
(define (lines-on p f n)
  (for/list ([l (placement-lines (placement f (paged-rows p f n)))] #:when (placed-line-in-sight? l))
    (list (flow-row-start (placed-line-line l)) (placed-line-top l) (+ (placed-line-top l) (placed-line-height l)))))
(define (texts p f)
  (for/list ([n (paged-count p)])
    (for/list ([l (placement-lines (placement f (paged-rows p f n)))] #:when (placed-line-in-sight? l))
      (rope-ref-string (text-flow-text f) (flow-row-start (placed-line-line l)) (flow-row-end (placed-line-line l))))))
(define row-high (flow-row-height (car (rows (flow-of (doc "x") '())))))
;; The pages of a text of paragraphs, each a string or (list string key value ...), so many rows high.
(define (pages-of high . paragraphs)
  (define strings (map (lambda (p) (if (pair? p) (car p) p)) paragraphs))
  (define d
    (for/fold ([d (doc (string-append (string-join strings "\n") "\n"))] [at 0] #:result d) ([p paragraphs] [s strings])
      (define end (+ at (string-length s)))
      (values (for/fold ([d d]) ([key+value (if (pair? p) (let two ([l (cdr p)]) (if (null? l) '() (cons (cons (car l) (cadr l)) (two (cddr l))))) '())])
                (if (eq? (car key+value) 'heading)
                    (put-property d at end 'heading (cdr key+value))
                    (put-property d end (add1 end) (car key+value) (cdr key+value))))
              (add1 end))))
  (define f (flow-of d '()))
  (texts (afresh f (* high row-high)) f))
;; a paragraph of so many rows, each a word
(define (rows-of word n) (string-join (for/list ([i n]) (string-append word (number->string i) (make-string 11 #\m))) " "))
(define (short pages) (for/list ([p pages]) (map (lambda (s) (car (regexp-match #rx"^[a-z]*[0-9]*" s))) p)))

(test-case "rows fill a page, and the rest goes on the next"
  (check-equal? (pages-of 3 "a" "b" "c" "d" "e") '(("a" "b" "c") ("d" "e" "")))
  (check-equal? (pages-of 3 "a" "b") '(("a" "b" "")))
  (check-equal? (texts (afresh (flow-of (doc "") '()) 100) (flow-of (doc "") '())) '(("")) "an empty text is one page"))

(test-case "a paragraph leaves no line alone at the bottom or the top of a page"
  (check-equal? (short (pages-of 4 "a" "b" "c" (rows-of "p" 4))) '(("a" "b" "c") ("p0" "p1" "p2" "p3") ("")))
  (check-equal? (short (pages-of 4 (rows-of "p" 5))) '(("p0" "p1" "p2") ("p3" "p4" "")))
  (check-equal? (short (pages-of 4 "a" (rows-of "p" 4))) '(("a" "p0" "p1") ("p2" "p3" "")))
  (check-equal? (short (pages-of 4 "a" "b" (rows-of "p" 3))) '(("a" "b") ("p0" "p1" "p2" "")) "of three lines none can go")
  (check-equal? (short (pages-of 1 (rows-of "p" 3))) '(("p0") ("p1") ("p2") ("")) "where only one fits it is alone"))

(test-case "a paragraph is kept whole, and with the next one, as a heading is without being told"
  (check-equal? (short (pages-of 4 "a" "b" (list (rows-of "p" 4) 'keep-together #t))) '(("a" "b") ("p0" "p1" "p2" "p3") ("")))
  (check-equal? (pages-of 3 "a" "b" '("title" keep-with-next #t) "c") '(("a" "b") ("title" "c" "")))
  (check-equal? (pages-of 4 "a" "b" '("title" heading 1) "c") '(("a" "b") ("title" "c" "")))
  (check-equal? (short (pages-of 4 "a" '("one" keep-with-next #t) '("two" keep-with-next #t) (rows-of "p" 3))) '(("a") ("one" "two") ("p0" "p1" "p2" ""))
                "nor may one line alone follow them")
  (check-equal? (pages-of 2 '("a" keep-with-next #t) '("b" keep-with-next #t) '("c" keep-with-next #t) "d") '(("a" "b") ("c" "d") ("")) "more than a page of them ends somewhere")
  (check-equal? (short (pages-of 2 (list (rows-of "p" 5) 'keep-together #t))) '(("p0" "p1") ("p2") ("p3" "p4") ("")) "and so does a paragraph higher than a page"))

(test-case "a page break that a person set, also two on one page and on empty paragraphs"
  (check-equal? (pages-of 5 "a" '("b" page-break-before #t) "c") '(("a") ("b" "c" "")))
  (check-equal? (pages-of 5 '("a" page-break-before #t) "b") '(("a" "b" "")) "the text's start has a page already")
  (check-equal? (pages-of 5 "a" '("b" page-break-before #t) '("c" page-break-before #t)) '(("a") ("b") ("c" "")))
  (check-equal? (pages-of 5 "a" '("" page-break-before #t) '("" page-break-before #t) "b") '(("a") ("") ("" "b" "")))
  (check-equal? (pages-of 2 "a" "b" '("c" page-break-before #t)) '(("a" "b") ("c" "")) "where a page ends anyway it is one break"))

(test-case "the space above a paragraph is left out where a page ends by itself, and kept below a break that was set; the space below it takes no page"
  (define (tops . paragraphs)
    (define d (for/fold ([d (doc "a\nb\nc\n")]) ([p paragraphs]) (apply put-property d p)))
    (define f (flow-of d '())) (define p (afresh f (* 2 row-high)))
    (for/list ([n (paged-count p)]) (map cadr (lines-on p f n))))
  (check-equal? (tops '(5 6 space-before 9)) (list (list 0 row-high) (list 0 row-high)))
  (check-equal? (tops '(5 6 space-before 9) '(5 6 page-break-before #t)) (list (list 0 row-high) (list 9) (list 0)))
  (check-equal? (tops '(3 4 space-after 9)) (list (list 0 row-high) (list 0 row-high))))

;; ---- tables -------------------------------------------------------------------------------------------

(define (table-doc before cells) (define-values (c _s) (insert-table (doc before) (string-length before) (table-text cells))) (define-values (d _b) (change-apply c (doc before))) d)
(define words-in-a-cell (string-join (for/list ([i 40]) (format "word~a" i)) " "))

(test-case "a table's row goes to the next page whole, and one higher than a page is cut between lines, all of which show once"
  (define d (table-doc "a\n" (list (list "1" "x") (list "2" (string-append "y\n" "y\n" "y")) (list "3" "z"))))
  (define f (flow-of d '()))
  (define p (afresh f (* 5 row-high)))
  (check-equal? (texts p f) '(("a" "1" "x") ("2" "y" "y" "y" "3" "z") ("")))
  (define tall (flow-of (table-doc "" (list (list "1" words-in-a-cell) (list "2" "z"))) '()))
  (define q (afresh tall (* 5 row-high)))
  (check-true (> (paged-count q) 2))
  (define shown (append* (for/list ([n (paged-count q)]) (lines-on q tall n))))
  (check-equal? (map car shown) (remove-duplicates (map car shown)))
  (check-equal? (length shown) (length (append-map (lambda (r) (flow-row-places tall r)) (rows tall))))
  (for ([l shown]) (check-true (<= 0 (cadr l) (caddr l) (* 5 row-high)) (format "~a" l))))

(test-case "a page does not end in a line of a merged cell that two rows share"
  (define d0 (table-doc "" (for/list ([i 8]) (list (if (= i 0) (string-join (for/list ([i 12]) (format "w~a" i)) "\n") "") (format "~a" i)))))
  (define t (text-table-at d0 0))
  (define-values (c _s) (merge-table-cells d0 (text-table-cell-from (text-table-cell-ref t 0 0)) (text-table-cell-from (text-table-cell-ref t 7 0))))
  (define-values (d _b) (change-apply c d0))
  (define f (flow-of d '()))
  (for ([high (in-range 60 200 7)])
    (define p (afresh f high))
    (define shown (append* (for/list ([n (paged-count p)]) (lines-on p f n))))
    (check-equal? (map car shown) (remove-duplicates (map car shown)) (format "~a high" high))
    (for ([l shown]) (check-true (<= 0 (cadr l) (caddr l) high) (format "~a high: ~a" high l)))))

;; what a page shows of a table's head once more, each row as its cells' texts and where it is
(define (again-on p f n)
  (for/list ([r (paged-rows p f n)] #:when (repeated-row? r))
    (cons (placed-row-y r) (for/list ([place (flow-row-places f (placed-row-row r))]) (rope-ref-string (text-flow-text f) (flow-row-start (flow-place-line place)) (flow-row-end (flow-place-line place)))))))
(define (own-texts p f)
  (for/list ([n (paged-count p)])
    (for/list ([l (placement-lines (placement f (filter-not repeated-row? (paged-rows p f n))))] #:when (placed-line-in-sight? l))
      (rope-ref-string (text-flow-text f) (flow-row-start (placed-line-line l)) (flow-row-end (placed-line-line l))))))
(define (headed n . cells) (for/fold ([d (table-doc "a\n" cells)]) ([i n]) (define at (text-table-row-break (list-ref (text-table-rows (text-table-at d 2)) i))) (put-property d at (add1 at) 'heading-row #t)))
(test-case "the rows that head a table stand again on each page that it goes on to, and take their room there (#521)"
  (define f (flow-of (apply headed 1 (cons '("head" "h") (for/list ([i 7]) (list (format "~a" i) "x")))) '()))
  (define p (afresh f (* 5 row-high)))
  (check-equal? (own-texts p f) '(("a" "head" "h" "0" "x" "1" "x") ("2" "x" "3" "x") ("4" "x" "5" "x") ("6" "x" "")))
  (check-equal? (for/list ([n 4]) (again-on p f n)) '(() ((0 "head" "h")) ((0 "head" "h")) ((0 "head" "h"))))
  (define high (flow-row-height (second (rows f))))
  (define second-page (paged-rows p f 1))
  (check-= (placed-row-y (second second-page)) high 0.01) (check-true (<= (+ high (placed-row-y (last second-page))) (* 5 row-high)))
  ;; two rows, and more than half a page of them
  (define two (flow-of (apply headed 2 (cons '("one" "h") (cons '("two" "h") (for/list ([i 9]) (list (format "~a" i) "x"))))) '()))
  (check-equal? (map cdr (again-on (afresh two (* 7 row-high)) two 1)) '(("one" "h") ("two" "h")))
  (check-equal? (again-on (afresh two (* 4 row-high)) two 1) '() "they would leave no room for the others"))
(test-case "when a row of the head becomes higher, so does what stands again on the pages after, which hold less"
  (define d (apply headed 1 (cons '("head" "h") (for/list ([i 20]) (list (format "~a" i) "x")))))
  (define h (make-flow-heights (flow-of d '())))
  (define room (* 8 row-high))
  (define p (all-pages h (flow-of d '()) room))
  (define c (changes-single (rope-length (rich-text-rope d)) 6 6 " that needs more than one row of its narrow cell"))
  (define-values (d* _back) (change-apply (rich-text-change c '()) d))
  (define f (flow-of d* '()))
  (define next (paged-next p (flow-heights-next h f c) room))
  (paged-measure! next f never)
  (check-equal? (marks next) (marks (afresh f room))))
(test-case "a row that is cut goes on below the head, each of its lines on one page"
  (define f (flow-of (headed 1 '("head" "h") (list "1" words-in-a-cell) '("2" "z")) '()))
  (for ([room (in-range (* 5 row-high) (* 9 row-high) 9)])
    (define p (afresh f room))
    (check-true (> (paged-count p) 1))
    (check-equal? (append* (own-texts p f)) (append* (own-texts (afresh f 100000) f)) (format "~a high" room))
    (for* ([n (in-range 1 (paged-count p))] [r (in-value (again-on p f n))] #:unless (null? r))
      (define head (flow-row-height (second (rows f))))
      (for ([l (placement-lines (placement f (filter-not repeated-row? (paged-rows p f n))))])
        (check-true (<= (- head 0.01) (placed-line-top l) (+ (placed-line-top l) (placed-line-height l)) (+ room 0.01)))))))
(test-case "a table, or a row in it, starts a page where a person said so, in its first cell alone (#521)"
  (define d (table-doc "a\n" '(("1" "x") ("2" "y") ("3" "z"))))
  (define (broken-at . places)
    (define said (for/fold ([d d]) ([place places])
                   (define end (text-table-cell-to (text-table-cell-ref (text-table-at d 2) (car place) (cadr place))))
                   (put-property d end (add1 end) 'page-break-before #t)))
    (define f (flow-of said '())) (texts (afresh f (* 9 row-high)) f))
  (check-equal? (broken-at '(0 0)) '(("a") ("1" "x" "2" "y" "3" "z" "")))
  (check-equal? (broken-at '(1 0) '(2 0)) '(("a" "1" "x") ("2" "y") ("3" "z" "")))
  (check-equal? (broken-at '(1 1)) '(("a" "1" "x" "2" "y" "3" "z" ""))))

;; the pages of s, with a page break at each "|"
(define (broken s high #:decorations [decorations '()] #:cell? [cell? #f])
  (define d (for/fold ([d (if cell? (table-doc "a\n" (list (list s "x"))) (doc s))]) ([m (regexp-match-positions* #rx"[|]" (if cell? (string-append "a\n" s) s))]) (put-property d (car m) (cdr m) 'page-break #t)))
  (define f (flow-of d decorations)) (define p (afresh f (* high row-high)))
  (values (texts p f) f p))
(define (broken-texts s high #:decorations [decorations (list)]) (define-values (t _f _p) (broken s high #:decorations decorations)) t)
(test-case "a page break in a paragraph: the text goes on at the top of the next page, in the same paragraph (#611)"
  (check-equal? (broken-texts "a\none | two\nb" 9) '(("a" "one |") (" two" "b")))
  (check-equal? (broken-texts "|two\nb|c|d" 9) '(("|") ("two" "b|") ("c|") ("d")))
  (check-equal? (broken-texts "one|\ntwo\r\n|\r\nthree" 9) '(("one|") ("two" "|") ("three")) "at a paragraph's end the next one starts the page, with no empty row")
  (check-equal? (broken-texts "one|" 9) '(("one|") ("")) "at the text's end there is a page for the caret")
  (check-equal? (broken-texts "a|b" 9 #:decorations (list (decoration-set (list (replace-range 1 2 "[page break]"))))) '(("a|") ("b")) "with words in its place")
  (check-equal? (broken-texts "a|b" 9 #:decorations (list (decoration-set (list (replace-range 0 3 "[...]"))))) '(("a|b")) "one in a fold breaks nothing")
  ;; what goes on is no first line: no indent, number or space above
  (define d (for/fold ([d (doc "x\none|two\n")]) ([said '((indent-first . 30) (space-before . 20) (space-after . 9))]) (put-property d 9 10 (car said) (cdr said))))
  (define f (flow-of (put-property d 5 6 'page-break #t) '()))
  (define second-row (third (rows f)))
  (check-equal? (flow-row-start second-row) 6) (check-false (flow-row-first? second-row))
  (check-true (> (flow-caret-x f (second (rows f)) 2) 29)) (check-= (flow-caret-x f second-row 6) 0 0.01)
  (check-equal? (flow-row-space-before second-row) 0) (check-equal? (flow-row-space-after (second (rows f))) 0) (check-equal? (flow-row-space-after second-row) 9)
  (check-= (flow-caret-x f (second (rows f)) 6 'before) (flow-caret-x f (second (rows f)) 5) 0.01 "the break takes no room")
  ;; one step over it, either way
  (define-values (q side) (flow-move f 5 'after 'right)) (check-equal? (list q side) '(6 after))
  (define-values (b bside) (flow-move f 6 'after 'left)) (check-equal? (flow-row-start (flow-row-at f b bside)) 2))
(test-case "in a table's cell a page break is only a row"
  (define-values (t f _p) (broken "one|two" 9 #:cell? #t))
  (check-equal? t '(("a" "one|" "two" "x" ""))))

(define (no-page-empty p f say) (for ([n (paged-count p)]) (check-true (pair? (lines-on p f n)) (format "~a: page ~a of ~a has something on it" say n (paged-count p)))))
(test-case "the first line of a cell that two rows share, when it hangs over the second row, leaves no page empty"
  (define d (table-doc "" (list (list words-in-a-cell "") '("" "y") '("z" "z"))))
  (define t (text-table-at d 0))
  (define-values (c _s) (merge-table-cells d (text-table-cell-from (text-table-cell-ref t 0 0)) (text-table-cell-from (text-table-cell-ref t 1 1))))
  (define-values (merged _b) (change-apply c d))
  ;; an element makes the first line higher than the least that a row has
  (define f (flow-of merged (list (decoration-set (list (virtual-text 0 (inline-view (inputs text-type #:key 0 "ok"))))))))
  (for ([room (in-range (* 3 row-high) (* 9 row-high) 7)])
    (define p (afresh f room))
    (no-page-empty p f (format "~a high" room))
    (check-equal? (append* (texts p f)) (append* (texts (afresh f 100000) f)) (format "~a high" room))))
(test-case "a paragraph that starts a page with space above it, and is kept together or with the next, does not leave that page empty"
  (for ([kept '((keep-together #t) (keep-with-next #t))])
    (define pages (short (pages-of 3 "a" (list* (rows-of "p" 5) 'page-break-before #t 'space-before 5 kept) "b")))
    (check-equal? (first pages) '("a"))
    (check-equal? (append* pages) '("a" "p0" "p1" "p2" "p3" "p4" "b" ""))
    (check-true (andmap pair? pages))))

;; ---- pages in general ---------------------------------------------------------------------------------

;; Every line is on one page, in order, and inside the room but for one higher than that.
(define (check-pages p f room say)
  (define shown (for/list ([n (paged-count p)]) (lines-on p f n)))
  (check-true (andmap pair? shown) (say "a page has something on it"))
  (define all (rows f))
  (when (andmap flow-line? all)
    (define high? (ormap (lambda (r) (> (flow-row-line-height r) room)) all))
    (unless high?
      (check-equal? (map car (append* shown)) (map flow-row-start all) (say "every line once"))
      (for* ([l (append* shown)]) (check-true (<= -0.01 (cadr l) (caddr l) (+ room 0.01)) (say (format "inside the room: ~a" l)))))))
(define (random-page-edit d)
  (define t (rich-text-rope d)) (define n (rope-length t))
  (define end (rope-line-end t (rope-offset->line t (random (add1 n)))))
  (define table (text-table-at d end))
  (define row (and table (= 0 (random 3)) (text-table-row-break (first (text-table-rows table)))))
  (cond
    [(and (> n 0) (= 0 (random 6)))     ; a page break anywhere
     (define at (random n)) (values (put-property d at (add1 at) 'page-break (= 0 (random 3))) #f)]
    [row (values (put-property d row (add1 row) 'heading-row (= 0 (random 2))) #f)]
    [(and (< end n) (= 0 (random 3)))
      (values (put-property d end (add1 end) (list-ref '(page-break-before keep-with-next keep-together) (random 3)) (list-ref '(#t #t #f) (random 3))) #f)]
    [else (random-edit d)]))

(test-case "after any edits the pages are those of the text laid out afresh, whatever of them was known"
  (random-seed 436)
  (for ([run 60])
    (define d0 (doc (string-append* (for/list ([_ 20]) (some-text)))))
    (define f0 (flow-of d0 '()))
    (define h0 (make-flow-heights f0))
    (for/fold ([d d0] [h h0] [p (all-pages h0 f0 100)] #:result (void)) ([step 14])
      (define-values (d* c) (random-page-edit d))
      (define set (if (= 0 (random 3)) (random-decorations (rope-length (rich-text-rope d*)))
                      (decoration-set-map (car (append (filter decoration-set? (drop (text-flow-sources (flow-heights-flow h)) 2)) (list empty-decoration-set)))
                                          (or c (changes-between (text-flow-text (flow-heights-flow h)) (rich-text-rope d*))))))
      (define f (flow-of d* (list set)))
      (define h* (if c (flow-heights-next h f c) (flow-heights-next h f)))
      (define room (if (= 0 (random 12)) 150 100))
      (define p* (paged-next p h* room))
      (define (say what) (format "run ~a, step ~a, room ~a: ~a, ~s ~s" run step room what (rope->string (rich-text-rope d*)) (property-set->list (rich-text-properties d*))))
      ;; what was kept is right, before and after some more is found
      (define fresh (marks (afresh f room)))
      (define (check-kept)
        (when (paged-known? p*) (check-equal? (marks p*) fresh (say "what was kept"))))
      (check-kept)
      (case (random 3)
        [(0) (define left (random 4)) (paged-measure! p* f (lambda () (set! left (sub1 left)) (< left 0)))]
        [else (paged-measure! p* f never) (check-equal? (marks p*) fresh (say "all")) (check-pages p* f room say)])
      (check-kept)
      (values d* h* p*))))

(test-case "a place is on the page that starts last before it"
  (define f (flow-of (doc (string-join (for/list ([i 200]) (format "line ~a" i)) "\n")) '()))
  (define p (make-paged (make-flow-heights f) (* 10 row-high)))
  (check-equal? (paged-page-of! p f (rope-line->offset (text-flow-text f) 35) 0) 3)
  (check-false (paged-known? p) "no further than there")
  (check-= (paged-count p) 20 3 "the rest is an estimate")
  (check-true (paged-page! p f 19)) (check-false (paged-page! p f 20))
  (check-equal? (paged-count p) 20)
  (for ([n 20])
    (define-values (pos off _skip) (paged-mark p n))
    (check-equal? (list (paged-page-of! p f pos off) (paged-page-of! p f pos -1)) (list n (max 0 (sub1 n))))))

(test-case "a key works out one page or two, and finds the others again"
  (define d (doc (string-join (for/list ([i 1000]) (string-append "line " (number->string i) (if (= 0 (modulo i 40)) (string-append "\n" (some-words)) ""))) "\n")))
  (define f (flow-of d '())) (define h (make-flow-heights f))
  (define p (all-pages h f (* 30 row-high)))
  (define at (rope-line->offset (rich-text-rope d) 500))
  (define c (changes-single (rope-length (rich-text-rope d)) at at "x"))
  (define d* (rich-text (changes-apply c (rich-text-rope d)) (rich-text-properties d)))
  (define f* (flow-of d* '()))
  (define next (paged-next p (flow-heights-next h f* c) (* 30 row-high)))
  (check-false (paged-known? next))
  (define worked 0)
  (paged-measure! next f* (lambda () (set! worked (add1 worked)) #f))
  (check-true (<= 1 worked 2) (format "~a pages" worked))
  (check-equal? (marks next) (marks (afresh f* (* 30 row-high)))))
