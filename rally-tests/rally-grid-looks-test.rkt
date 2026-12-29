#lang racket/base
;; What a cell's style says since 0.41: an indent and text that is whole or not there (rally #515), a mark (#500), double lines (#623), and all of
;; it copied as an HTML table (#540).
(require rackunit racket/list racket/match racket/string
         "../rally/private/base/geom.rkt" "../rally/private/runtime/display-list.rkt" "../rally/private/runtime/root.rkt" "../rally/private/drawing/color.rkt" "../rally/private/drawing/theme.rkt"
         "../rally/private/drawing/text-style.rkt" "../rally/private/drawing/text-layout.rkt" "../rally/private/mechanisms/grid-source.rkt" "../rally/private/mechanisms/cell-look.rkt" "../rally/private/mechanisms/accessibility.rkt"
         "../rally/private/elements/grid-view.rkt" "../rally/private/theme/default.rkt" "../rally/private/host/headless.rkt" (only-in "../rally/private/mechanisms/input.rkt" shortcut-mod) "../rally/private/tree/clipboard.rkt"
         "../rally/private/tree/element.rkt" (only-in "../rally/private/base/rich-text.rkt" rich-text text-table-at text-table-rows text-table-row-cells text-table-cell-row-span text-table-cell-column-span)
         (only-in "../rally-text/html.rkt" html->styled-text) "../rally-text/styled-text.rkt" (only-in "../rally-text/table-text.rkt" styled-text-document))

(define red "#ff0000") (define blue "#0000ff")
;; cells: a hash from (row . column) to (cons text style)
(define (grid cells #:align [align 'start] #:merges [merges '()] #:kind [kind (lambda (r c) 'plain)] #:theme [theme light-theme] #:width [width 70] #:row-height [row-height 20] #:frozen [frozen 0])
  (define el
    (grid-view #:source (grid-source #:rows (lambda () 40) #:columns (lambda () 20) #:cell (lambda (r c) (let ([x (hash-ref cells (cons r c) #f)]) (if x (car x) "")))
                                     #:cell-style (lambda (r c) (let ([x (hash-ref cells (cons r c) #f)]) (and x (cdr x)))) #:align (lambda (r c) align) #:cell-kind kind
                                     #:merges (and (pair? merges) (lambda (range) merges)))
               #:column-width width #:row-height row-height #:frozen-rows frozen))
  (define hl (make-headless el #:width 500 #:height 300 #:theme theme))
  (root-focus! (headless-root hl) el)
  (headless-frame! hl)
  (values el hl))
(define (cell el r c) (let ([b (grid-view-cell-rect el r c)]) (map inexact->exact (list (rect-x b) (rect-y b) (rect-w b) (rect-h b)))))
;; Everything drawn, each operation with the clip it is in.
(define (drawn el)
  (let walk ([ops (element-display-list el)] [clip (rect 0 0 10000 10000)])
    (append* (for/list ([op (in-list ops)])
               (match op
                 [(list 'clip x y w h inner) (walk inner (rect-intersect clip (rect x y w h)))]
                 [(list 'translate 0 0 inner) (walk inner clip)]
                 [(list 'translate _ _ inner) (walk inner clip)]
                 [_ (list (cons clip op))])))))
(define (same? a b) (and (or (string? a) (rgba? a)) (equal? (parse-color a) (parse-color b))))
(define (fills el color)
  (filter values
          (for/list ([d (in-list (drawn el))])
            (match (cdr d)
              [(list 'fill-rect (? (lambda (p) (same? p color))) x y w h)
               (define b (rect-intersect (car d) (rect x y w h)))
               (and (not (rect-empty? b)) (map inexact->exact (list (rect-x b) (rect-y b) (rect-w b) (rect-h b))))]
              [_ #f]))))
(define (paths el color) (for/list ([d (in-list (drawn el))] #:when (match (cdr d) [(list 'fill-path (? (lambda (p) (same? p color))) _ ...) #t] [_ #f])) (cddddr d)))
;; the texts drawn, each with its left end
(define (texts el)
  (for*/list ([d (in-list (drawn el))] [t (in-value (match (cdr d)
                                                       [(list 'text (list (list (cons s _)) _ ...) _ x _ ...) (cons s (inexact->exact x))]
                                                       [_ #f]))] #:when t)
    t))

;; ---- indents and whole texts (#515) -----------------------------------------------------------------------

(define (text-place el s) (for/or ([t (in-list (texts el))]) (and (equal? (car t) s) (cdr t))))
(test-case "an indent moves a text in at the side it is aligned to"
  (define (place align indent)
    (define-values (el hl) (grid (hash '(1 . 1) (cons "abc" (cell-style #:indent indent))) #:align align))
    (text-place el "abc"))
  (check-equal? (- (place 'start 12) (place 'start 0)) 12)
  (check-equal? (- (place 'end 12) (place 'end 0)) -12)
  (check-equal? (- (place 'center 12) (place 'center 0)) 0 "one in the middle has no side to begin at"))

(test-case "rows as high as their content, fitted columns and long texts count the indent"
  (define (height indent)
    (define-values (el hl) (grid (hash '(1 . 1) (cons "one two three" (cell-style #:wrap? #t #:indent indent))) #:width 100 #:row-height 'content))
    (cadddr (cell el 1 1)))
  (check-true (> (height 50) (height 0)))
  (define-values (el hl) (grid (hash '(1 . 1) (cons "a text that is longer than its cell" (cell-style #:overflow? #t #:indent 20)))))
  (check-equal? (text-place el "a text that is longer than its cell") (+ (car (cell el 1 1)) 6 20) "it goes on over the next cells, from its indent"))

(test-case "a text that is shown whole or not at all"
  (define (shown s width style)
    (define-values (el hl) (grid (hash '(1 . 1) (cons s style)) #:width width #:align 'end))
    (map car (filter (lambda (t) (or (equal? (car t) s) (regexp-match? #rx"^#+$" (car t)) (regexp-match? #rx"\u2026" (car t)))) (texts el))))
  (define whole (cell-style #:whole? #t))
  (check-equal? (shown "24004" 100 whole) '("24004"))
  (check-true (andmap (lambda (s) (regexp-match? #rx"^#+$" s)) (shown "24004" 34 whole)) "no part of the number")
  (check-equal? (length (shown "24004" 34 whole)) 1)
  (check-equal? (shown "24004" 34 (cell-style #:whole? #t #:wrap? #t #:overflow? #t)) (shown "24004" 34 whole) "it neither wraps nor runs over")
  (check-equal? (filter (lambda (s) (regexp-match? #rx"^#" s)) (shown "24004" 16 whole)) '("#") "one at least")
  (define-values (el hl) (grid (hash '(1 . 1) (cons "24004" whole)) #:width 34))
  (check-equal? (grid-view-text-at el 1 1) "24004" "the text is still the cell's"))

;; ---- marks (#500) --------------------------------------------------------------------------------------------

(define commented (cell-style #:mark (cell-mark "Has a comment" #:color red)))
(define (nodes el) (let walk ([ns (accessibility-nodes el)]) (append* (for/list ([n (in-list ns)]) (cons n (walk (filter accessibility-node? (accessibility-node-children n))))))))
(test-case "a mark is in the upper corner at the end of its cell, over a fill and in a selected cell"
  (define-values (el hl) (grid (hash '(1 . 1) (cons "x" (cell-style #:fill blue #:mark (cell-mark "Has a comment" #:color red))))))
  (check-equal? (length (paths el red)) 1)
  (grid-view-select! el '(cell 1 1)) (headless-frame! hl)
  (check-equal? (length (paths el red)) 1)
  (define order (map cadr (filter (lambda (d) (memq (cadr d) '(fill-rect fill-path))) (drawn el))))
  (check-not-false (memq 'fill-path order))
  (check-true (ormap (lambda (n) (equal? (assq 'description (accessibility-node-extras n)) '(description . "Has a comment"))) (nodes el))))
(test-case "a merged range has the mark of its first cell, and says both things"
  (define-values (el hl) (grid (hash '(1 . 1) (cons "x" commented) '(2 . 2) (cons "y" commented)) #:merges (list (grid-range 1 1 2 2))))
  (check-equal? (length (paths el red)) 1)
  (check-true (ormap (lambda (n) (let ([d (assq 'description (accessibility-node-extras n))]) (and d (string-prefix? (cdr d) "Merged cell") (string-suffix? (cdr d) "Has a comment")))) (nodes el))))
(test-case "a mark in a frozen row stays, and its words are a tooltip over the cell"
  (define-values (el hl) (grid (hash '(0 . 1) (cons "x" commented) '(0 . 2) (cons "y" (cell-style #:mark (cell-mark "Another"))) '(3 . 1) (cons "z" commented)) #:frozen 1))
  (grid-view-scroll-to! el 39 1) (headless-frame! hl)
  (check-equal? (length (paths el red)) 1)
  (define r (headless-root hl))
  (define (tip-over row column)
    (match-define (list x y w h) (cell el row column))
    (headless-move! hl (+ x 20) (+ y 10))
    (define due (root-next-deadline r))
    (when due (root-tick! r (add1 due)))
    (let ([t (root-tooltip r)]) (and t (property t 'text))))
  (check-equal? (tip-over 0 1) "Has a comment")
  (check-equal? (tip-over 0 2) "Another" "from one cell to the next")
  (check-false (tip-over 39 1)))

;; ---- double lines (#623) ---------------------------------------------------------------------------------------

(define double (cell-line #:kind 'double #:color red))
(define (bordered border) (cons "" (cell-style #:border border)))
(test-case "a double line is two with a gap as wide as one"
  (define-values (el hl) (grid (hash '(2 . 2) (bordered (cell-border #:bottom double)))))
  (match-define (list x y w h) (cell el 2 2))
  (check-equal? (sort (map (lambda (b) (cons (cadr b) (cadddr b))) (fills el red)) < #:key car) (list (cons (+ y h -2) 1) (cons (+ y h) 1)))
  ;; what is between them is the ground, drawn after the grid's own line
  (define ground (theme-color light-theme 'surface))
  (check-not-false (member (list (- x 2) (+ y h -1) (+ w 3) 1) (fills el ground))))
(test-case "a double line wins over a single one as wide, on either side, and loses to a wider"
  (define (shown a b)
    (define-values (el hl) (grid (hash '(2 . 2) (bordered (cell-border #:bottom a)) '(3 . 2) (bordered (cell-border #:top b)))))
    (list (pair? (fills el red)) (pair? (fills el blue))))
  (check-equal? (shown double (cell-line #:width 3 #:color blue)) '(#t #f))
  (check-equal? (shown (cell-line #:width 3 #:color blue) double) '(#t #f))
  (check-equal? (shown (cell-line #:width 4 #:color blue) double) '(#f #t)))
(test-case "no double line crosses the gap of another where they meet"
  (define (all l) (cell-border #:top l #:right l #:bottom l #:left l))
  (define-values (el hl) (grid (for*/hash ([r '(2 3)] [c '(2 3)]) (values (cons r c) (bordered (all double))))))
  (define boxes (fills el red))
  (define (red-at? x y) (for/or ([b (in-list boxes)]) (match b [(list bx by w h) (and (<= bx x) (< x (+ bx w)) (<= by y) (< y (+ by h)))])))
  (define (corner r c) (match (cell el r c) [(list x y _ _) (for/list ([dy 3]) (for/list ([dx 3]) (red-at? (+ x -2 dx) (+ y -2 dy))))]))
  (check-equal? (corner 2 2) '((#t #t #t) (#t #f #f) (#t #f #t)) "an outer corner")
  (check-equal? (corner 3 3) '((#t #f #t) (#f #f #f) (#t #f #t)) "four that meet")
  (check-equal? (corner 2 3) '((#t #t #t) (#f #f #f) (#t #f #t)) "one that goes off"))

;; ---- copied with their looks (#540) -----------------------------------------------------------------------------

(define (copied el hl)
  (define board (memory-clipboard))
  (current-clipboard board)
  (headless-key! hl #\c #:mods (list (shortcut-mod)))
  (define got (make-hasheq))
  (for ([form '(text html)]) (request-clipboard (list form) (lambda (f v) (hash-set! got form v))))
  (values (hash-ref got 'text) (hash-ref got 'html)))
(define (select! el top left bottom right)
  (set-property! el 'selection (grid-selection top left bottom right)))
(test-case "copied cells are an HTML table beside their text"
  (define-values (el hl)
    (grid (hash '(0 . 0) (cons "Title & \"more\"" (cell-style #:text (text-style #:weight 'bold #:size 2 #:color blue) #:fill "#ffeeaa"))
                '(1 . 0) (cons "a\nb" (cell-style #:wrap? #t #:vertical-align 'top #:indent 12 #:text (text-style #:slant 'italic #:underline 'line #:strike 'line)))
                '(1 . 1) (cons "<12>" (cell-style #:border (cell-border #:top (cell-line) #:bottom (cell-line #:kind 'double #:color red) #:left (cell-line #:width 2 #:kind 'dashed #:color 'accent))))
                '(1 . 2) (cons "  two  spaces" #f))
          #:merges (list (grid-range 0 0 0 2))))
  (select! el 0 0 1 2) (headless-frame! hl)
  (define-values (text html) (copied el hl))
  (check-equal? text "Title & \"more\"\t\t\n\"a\nb\"\t<12>\t  two  spaces" "the text is as before")
  (for ([part (list "<col width=\"70\"><col width=\"70\"><col width=\"70\">" "<td colspan=\"3\" style=\"" "color:#0000FF" "background-color:#FFEEAA" "font-weight:bold" "<b>Title &amp; &quot;more&quot;</b></td></tr>" " bgcolor=\"#FFEEAA\"" "</s></u></i></td>"
                    "font-style:italic" "text-decoration: underline line-through" "vertical-align:top" "white-space:normal" "padding-left:18px" "mso-char-indent-count:1" "a<br style=\"mso-data-placement:same-cell\">b"
                    "border-top:1px solid;" "border-bottom:3px double #FF0000" "border-left:2px dashed #" "&lt;12&gt;" "<td>&nbsp;&nbsp;two &nbsp;spaces</td>")])
    (check-true (string-contains? html part) part))
  (check-equal? (length (regexp-match* #rx"<td" html)) 4 "no cell for those that the merged one covers")
  ;; and Rally's own reader makes the same table of it
  (define d (styled-text-document (html->styled-text html #:rich? #t)))
  (define t (text-table-at d 0))
  (check-equal? (map (lambda (r) (length (text-table-row-cells r))) (text-table-rows t)) '(1 3))
  (check-equal? (text-table-cell-column-span (car (text-table-row-cells (car (text-table-rows t))))) 3))
(test-case "a role is written as its color, with the ink that is read on it; plain text has none"
  (for ([theme (list light-theme dark-theme)])
    (define-values (el hl) (grid (hash '(0 . 0) (cons "a" (cell-style #:fill 'match)) '(0 . 1) (cons "b" (cell-style))) #:theme theme))
    (select! el 0 0 0 1) (headless-frame! hl)
    (define-values (_text html) (copied el hl))
    (define cells (regexp-match* #rx"<td[^>]*>" html))
    (check-regexp-match #rx"[\";]color:#[0-9A-F]+;background-color:#[0-9A-F]+" (car cells))
    (check-false (regexp-match? #rx"color:" (cadr cells)))))
(test-case "headings are heading cells"
  (define-values (el hl) (grid (hash '(0 . 0) (cons "Head" #f)) #:kind (lambda (r c) (if (= r 0) 'header 'plain))))
  (select! el 0 0 1 0) (headless-frame! hl)
  (define-values (_text html) (copied el hl))
  (check-true (string-contains? html "<tr><th style=\"text-align:left\" align=\"left\">Head</th></tr><tr><td></td></tr>") html))
(test-case "of very many cells only the text is copied"
  (define el (grid-view #:source (grid-source #:rows (lambda () 30000) #:columns (lambda () 1) #:cell (lambda (r c) "x"))))
  (define hl (make-headless el #:width 300 #:height 200 #:theme light-theme))
  (root-focus! (headless-root hl) el) (headless-frame! hl)
  (select! el 0 0 29999 0)
  (define-values (text html) (copied el hl))
  (check-false html)
  (check-equal? (string-length text) 59999))

(test-case "a style with all of it goes through data and back, and refuses what is none"
  (define s (cell-style #:indent 12 #:whole? #t #:mark (cell-mark "Has a comment" #:color 'accent) #:border (cell-border #:top (cell-line #:kind 'double))))
  (check-equal? (data->cell-style (cell-style->data s)) s)
  (for ([bad (list (hasheq 'indent -1) (hasheq 'indent "2") (hasheq 'whole? 1) (hasheq 'mark "x") (hasheq 'mark (hasheq 'color 'accent)) (hasheq 'mark (hasheq 'text "x" 'more 1)))])
    (check-false (data->cell-style bad))))
