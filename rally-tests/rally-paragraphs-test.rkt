#lang racket/base
;; How a text view shows lists (rally #435) and what paragraphs say of tab stops, line spacing, borders and what is behind them (#477): on the screen, at
;; another size, in pages, in a table that is read from the right, and to a screen reader.
(require rackunit racket/list racket/string "random-text.rkt" "../rally/private/base/text-lib.rkt" "../rally/private/base/rich-text.rkt" "../rally/private/base/geom.rkt"
         "../rally/private/mechanisms/text-flow.rkt" "../rally/private/mechanisms/tab-stops.rkt" "../rally/private/drawing/font.rkt" "../rally/private/tree/text-decoration.rkt"
         "../rally/private/theme/default.rkt" "../rally/private/elements/text-view.rkt" "../rally/private/host/headless.rkt" "../rally/private/mechanisms/accessibility.rkt"
         "../rally/private/mechanisms/page-layout.rkt" "../rally/private/windows/pages.rkt" "../rally/private/drawing/gfx.rkt" (submod "../rally/private/drawing/gfx.rkt" recording) "../rally/private/drawing/print-page.rkt" "../rally/private/drawing/shaped-text.rkt")

(define plain (font #:size 14 #:family 'sans-serif))
;; paragraphs as in lists-test.rkt: a string, or (list string key value ...)
(define (document . paragraphs)
  (for/fold ([d (doc (string-append (string-join (map (lambda (p) (if (pair? p) (car p) p)) paragraphs) "\n") "\n"))] [at 0] #:result d) ([p paragraphs])
    (define end (+ at (string-length (if (pair? p) (car p) p))))
    (values (let loop ([d d] [l (if (pair? p) (cdr p) '())]) (if (null? l) d (loop (put-property d end (add1 end) (car l) (cadr l)) (cddr l))))
            (add1 end))))
(define (flow d #:width [w 400] #:zoom [zoom 1])
  (make-text-flow (rich-text-rope d) #:theme light-theme #:font (font #:size (* zoom 14) #:family 'sans-serif) #:ink "black" #:width w #:properties (rich-text-properties d) #:zoom zoom
                  #:sources (list (styled-text-source (rich-text-properties d)) (paragraph-source (rich-text-properties d) #:zoom zoom))))
(define (x-of f pos) (flow-caret-x f (flow-row-at f pos) pos))
(define (heights f) (map flow-row-height (rows f)))
(define (place d words) (caar (regexp-match-positions (regexp-quote words) (rope->string (rich-text-rope d)))))

(test-case "text goes to the stops of its paragraph: from there, up to there, on both sides, and with its decimal sign there"
  (define stops '((100 start #f) (200 end #f) (250 center #f) (320 decimal #f)))
  (define d (document (list "a\tstart\tend\tmid\t12.75" 'tab-stops stops)))
  (define f (flow d))
  (define (at words) (x-of f (place d words)))
  (define (after words) (x-of f (+ (place d words) (string-length words))))
  (check-= (at "start") 100 0.6)
  (check-= (after "end") 200 0.6)
  (check-= (/ (+ (at "mid") (after "mid")) 2) 250 0.6)
  (check-= (at ".75") 320 0.6))

(test-case "where a number has its decimal sign"
  (check-equal? (map decimal-sign '("12.5" "1,234.5" "1.234,5" "1,234" "12" "3,5")) '(2 5 5 #f #f 1)))

(test-case "text with no room before its stop goes on where it is, and past the last stop tabs are as they were"
  (define d (document (list "a long beginning\tx\ty" 'tab-stops '((30 start #f)))))
  (define f (flow d))
  (check-true (> (x-of f (place d "x")) (x-of f (place d "\tx"))))
  (check-true (> (x-of f (place d "y")) (x-of f (place d "\ty")))))

(test-case "a line's spacing is of each of its rows, and never less than one"
  (define s "word word word word word word word word word word word word")
  (define (all d) (apply + (heights (flow d #:width 150))))
  (define after (last (heights (flow (document s) #:width 150))))
  (define (own spacing) (- (all (document (list s 'line-spacing spacing))) after))
  (check-= (own 4) (* 2 (own 2)) 0.01))

(test-case "paragraphs that say the same of their borders are in one box, and an edit of one draws the others' anew"
  (define (boxed s) (list s 'border-top 2 'border-bottom 2 'background "yellow"))
  (define (all . paragraphs) (heights (flow (apply document paragraphs))))
  (define row (first (all "a")))
  (define alone (all (boxed "a") "b"))
  (check-true (> (first alone) row))
  (check-equal? (second alone) row)
  (define two (all (boxed "a") (boxed "b") "c"))
  (check-true (< (+ (first two) (second two)) (* 2 (first alone))) "one box has two edges, not four")
  (define apart (all (boxed "a") (list "b" 'border-top 1) "c"))
  (check-equal? (first apart) (first alone) "another border is another box"))

(test-case "all that a paragraph says in lengths follows the zoom"
  (define d (document (list "a\tb" 'indent-start 30 'tab-stops '((100 start #f)) 'space-before 10 'border-top 2) (list "item" 'list-level 2)))
  (define-values (f g) (values (flow d) (flow d #:zoom 2)))
  (for ([words '("a" "b" "item")])
    (check-= (x-of g (place d words)) (* 2 (x-of f (place d words))) 1.5 words))
  (check-= (first (heights g)) (* 2 (first (heights f))) 2))

(test-case "a table whose first letter is read from the right has its first column there, and the keys go the way that is seen"
  (define-values (change _sel) (insert-table (doc "x\n") 2 (table-text '(("\u05D7\u05D3\u05E8" "one") ("2" "3")) #:column-widths '(100 80))))
  (define-values (d _back) (change-apply change (doc "x\n")))
  (define f (flow d))
  (define cells (append-map (lambda (r) (if (flow-row-table r) (flow-row-cells r) '())) (rows f)))
  (define (left i) (rect-x (flow-cell-bounds (list-ref cells i))))
  (check-true (> (left 0) (left 1)))
  (check-true (> (+ (left 0) (rect-w (flow-cell-bounds (first cells)))) 395) "it stands at the right")
  (define second-row (text-table-row-cells (second (text-table-rows (text-table-at d 3)))))
  (define-values (from to) (values (text-table-cell-from (first second-row)) (text-table-cell-from (second second-row))))
  ;; a number alone in its cell stands where the table's letters start
  (check-true (> (flow-x-at f from) (- 395 20)) "a number reads the table's way")
  (define-values (once side) (flow-move f (text-table-cell-to (first second-row)) 'after 'left))
  (define-values (twice _side) (flow-move f once side 'left))
  (check-equal? (list once twice) (list from to) "left of the first cell's number is the second cell"))

(define (rich d) (make-editor-state (rope->string (rich-text-rope d)) #:properties (rich-text-properties d) #:extensions (list (rich-text-extension))))
(define n '(list-level 1 list-marker decimal))
(define all-of-it
  (document (cons "one" n) (list* "two" 'border-top 1 'background "yellow" n) (list "a\tb" 'tab-stops '((200 end dots) (300 start line)) 'line-spacing 2)
            (append (cons "three" n) '(list-start continue)) (list "bullet" 'list-level 2)))
(define (labels l) (cond [(and (accessibility-node? l) (eq? (accessibility-node-role l) 'label)) (list (accessibility-node-name l))]
                         [(accessibility-node? l) (append-map labels (accessibility-node-children l))]
                         [else '()]))

(test-case "a view draws all of it, in pages too, and a screen reader is told the numbers"
  (for ([pages (list #f (page-setup #:paper '(400 . 300) #:margins 30))])
    (define el (text-view (rich all-of-it) #:styled? #t #:pages pages))
    (define hl (make-headless el #:width 460 #:height 340 #:theme light-theme))
    (headless-frame! hl)
    (headless-paint-all! hl)
    (check-equal? (labels (accessibility-root el)) '("1." "2." "3." "\u2022"))
    ;; the numbers follow an edit
    (text-view-select! el 0 4)
    (text-view-run! el 'delete-back)
    (headless-frame! hl)
    (check-equal? (labels (accessibility-root el)) '("1." "2." "\u2022"))))

(test-case "and so does a printed page"
  (define pages (paginate-text (rich all-of-it) (page-setup #:paper '(400 . 300) #:margins 30)))
  (define g (make-gfx 400 300 1))
  ((print-page-draw (first pages)) g)
  (define texts
    (let loop ([v (recorded g)])
      (cond [(shaped-text? v) (list (string-append* (map styled-run-text (shaped-text-runs v))))]
            [(vector? v) (loop (vector->list v))] [(pair? v) (append (loop (car v)) (loop (cdr v)))] [else '()])))
  (for ([shown '("1." "one" "3." "\u2022")]) (check-true (ormap (lambda (t) (string-contains? t shown)) texts) (format "~a in ~s" shown texts))))
