#lang racket/base
;; Sheets of paper side by side in a text view, and the place of the view in a table's row that is higher than a page (rally #521): where the sheets are, what a press,
;; a key, a zoom and the wheel do there, and that an edit elsewhere moves nothing.
(require rackunit racket/list racket/string "random-text.rkt" "../rally/private/base/text-lib.rkt" "../rally/private/base/rich-text.rkt" "../rally/private/base/geom.rkt"
         (only-in "pixels.rkt" get-argb-pixels) "../rally/private/elements/text-view.rkt" "../rally/private/host/headless.rkt" "../rally/private/mechanisms/page-layout.rkt"
         "../rally/private/mechanisms/accessibility.rkt" "../rally/private/tree/semantics.rkt" "../rally/private/mechanisms/text-view-state.rkt" "../rally/private/mechanisms/placed-text.rkt"
         "../rally/private/runtime/root.rkt" "../rally/private/theme/default.rkt" "../rally/private/tree/element-author.rkt"
         (only-in "../rally/private/elements/text/geometry.rkt" placed) (only-in "../rally/private/mechanisms/text-flow.rkt" flow-row-start))

(define gap 16) (define bar 8)
(define paper (page-setup #:paper '(300 . 400) #:margins 50))
(define (rich d) (make-editor-state (rich-text-rope d) #:properties (rich-text-properties d) #:extensions (list (history-extension) (rich-text-extension))))
(define (plain text) (rich (rich-text (string->rope text) empty-property-set)))
(define lines (string-join (for/list ([i 100]) (format "line ~a" i)) "\n"))
(define (show el #:width [w 700] #:height [h 300])
  (define hl (make-headless el #:width w #:height h #:theme light-theme))
  (root-focus! (headless-root hl) el) (headless-frame! hl) hl)
(define (rest! hl)
  (define r (headless-root hl))
  (let loop ([n 0]) (define at (root-next-deadline r)) (cond [(> n 5000) (fail "it never rests")] [at (root-tick! r at) (headless-frame! hl) (loop (add1 n))])))
(define (key! hl key . mods) (root-key! (headless-root hl) 'key-down key #:mods mods) (headless-frame! hl))
(define (wheel! hl dy #:dx [dx 0]) (root-pointer! (headless-root hl) 'wheel 100 100 #:dy dy #:dx dx) (headless-frame! hl))
(define (click! hl x y) (for ([type '(pointer-down pointer-up)]) (root-pointer! (headless-root hl) type x y)) (headless-frame! hl))
(define (offset-of el line) (rope-line->offset (editor-state-text (text-view-document el)) line))
(define (first-of-page el n) (for/first ([i (in-range 1 101)] #:when (= n (text-view-page-at el (offset-of el i)))) (offset-of el i)))
(define (flatten-nodes nodes) (append-map (lambda (n) (cons n (flatten-nodes (filter accessibility-node? (accessibility-node-children n))))) nodes))
(define (caret el) (define-values (_a c) (text-view-selection el)) c)
(define (at el pos) (text-view-position-rect el pos))
;; where each line in view is, by the place that it starts at
(define (seen el) (for/list ([l (placement-lines (placed el))]) (list (flow-row-start (placed-line-line l)) (placed-line-x l) (placed-line-top l) (placed-line-in-sight? l))))
(define (place el) (define s (text-view-state-of el)) (list (text-view-state-top s) (text-view-state-offset s) (text-view-state-part s)))

(test-case "two sheets are side by side, in the middle of the view, and the third below the first"
  (define el (text-view (plain lines) #:pages paper #:pages-across 2)) (define hl (show el #:height 900)) (rest! hl)
  (define left (/ (- (- 700 bar) 616) 2))
  (define starts (for/list ([n '(1 2 3)]) (at el (first-of-page el n))))
  (check-= (rect-x (first starts)) (+ left 50) 1/2)
  (check-= (rect-x (second starts)) (+ left 50 300 gap) 1/2)
  (check-= (rect-x (third starts)) (rect-x (first starts)) 1/2)
  (check-equal? (rect-y (first starts)) (rect-y (second starts)))
  (check-= (- (rect-y (third starts)) (rect-y (first starts))) (+ 400 gap) 1/2)
  ;; as many pages as one below another, and each line on the same
  (define one (text-view (plain lines) #:pages paper)) (show one #:height 900)
  (for ([i (in-range 1 101 9)]) (check-equal? (text-view-page-at el (offset-of el i)) (text-view-page-at one (offset-of one i)) (format "line ~a" i)))
  ;; a press goes to the sheet that it is on, or nearest to
  (define second-one (second starts))
  (click! hl (+ (rect-x second-one) 1) (+ (rect-y second-one) 2)) (check-equal? (caret el) (first-of-page el 2))
  (click! hl (rect-x (first starts)) (+ (rect-y second-one) 2)) (check-equal? (caret el) 0)
  (click! hl 680 (+ (rect-y second-one) 2)) (check-equal? (text-view-page-at el (caret el)) 2)
  ;; down from the last line of a page goes to the top of the one beside it
  (text-view-select! el (sub1 (first-of-page el 2)) (sub1 (first-of-page el 2)))
  (key! hl 'down) (check-equal? (text-view-page-at el (caret el)) 2) (check-equal? (rect-y (at el (caret el))) (rect-y second-one)))

(test-case "each sheet is drawn at its place with its own lines and its footer"
  (define setup (page-setup #:paper '(300 . 400) #:margins 50 #:footer (lambda (n _count) (format "p~a" n))))
  (define el (text-view (plain lines) #:pages setup #:pages-across 2)) (define hl (show el #:height 440)) (rest! hl)
  (define labels (filter (lambda (n) (and (eq? (accessibility-node-role n) 'label) (regexp-match? #rx"^p" (accessibility-node-name n)))) (flatten-nodes (accessibility-nodes el))))
  (check-equal? (take (map accessibility-node-name labels) 2) '("p1" "p2"))
  ;; the same pixels as where the sheets are one below another
  (define one (text-view (plain lines) #:pages setup)) (define hl-one (show one #:width 400 #:height 440)) (rest! hl-one)
  (define (pixels hl x) (define bs (make-bytes (* 4 300 400))) (get-argb-pixels (headless-picture hl) x gap 300 400 bs) bs)
  (for ([page '(1 2)] [x (list 38 (+ 38 300 gap))])
    (text-view-select! one (first-of-page one page) (first-of-page one page)) (text-view-scroll-to-page! one page) (headless-frame! hl-one)
    (text-view-select! el (first-of-page el page) (first-of-page el page)) (text-view-scroll-to-page! el 1) (headless-frame! hl)
    (check-true (bytes=? (pixels hl x) (pixels hl-one 46)) (format "page ~a" page))))

(test-case "a view that fits as many as it has room for, and no more than there are"
  (define (columns el) (length (remove-duplicates (map cadr (seen el)))))
  (for ([w '(300 655 656 972 1300)] [n '(1 1 2 3 4)])
    (define el (text-view (plain lines) #:pages paper #:pages-across 'fit)) (show el #:width w) (check-equal? (columns el) n (format "~a wide" w)))
  (define short (text-view (plain "one") #:pages paper #:pages-across 'fit)) (show short #:width 1300)
  (check-= (rect-x (at short 0)) (+ 50 (/ (- (- 1300 bar) 300) 2)) 1/2)
  ;; smaller sheets, more of them
  (define small (text-view (plain lines) #:pages paper #:pages-across 'fit #:zoom 1/2)) (show small #:width 641) (check-equal? (columns small) 3))

(test-case "read from the right, the first sheet is at the right"
  (define el (text-view (plain lines) #:pages paper #:pages-across 2 #:direction 'rtl)) (show el #:height 900)
  (check-true (> (rect-x (at el (first-of-page el 1))) (rect-x (at el (first-of-page el 2))))))

(test-case "scrolling goes over the rows of sheets evenly, down and up, and the page below keeps its place"
  (for ([k '(2 3)])
    (define el (text-view (plain lines) #:pages paper #:pages-across k)) (define hl (show el #:width 1000)) (rest! hl)
    (define (walk way) (let loop ([l (list (seen el))]) (wheel! hl way) (if (equal? (seen el) (car l)) l (loop (cons (seen el) l)))))
    (define down (walk 0.3)) (define up (walk -0.3))
    (check-equal? (length down) (length up)) (check-equal? (place el) '(0 0 #f))
    (text-view-scroll-to-page! el (add1 k)) (headless-frame! hl)
    (check-= (rect-y (at el (first-of-page el (add1 k)))) (+ gap 50) 1)))

(test-case "a row of sheets wider than the view scrolls sideways, and to the caret"
  (define el (text-view (plain lines) #:pages paper #:pages-across 2)) (define hl (show el #:width 360)) (rest! hl)
  (define there (first-of-page el 2))
  (text-view-select! el there there) (headless-frame! hl)
  (check-true (< 0 (rect-x (at el there)) 350))
  (text-view-select! el 0 0) (headless-frame! hl)
  (check-true (< 0 (rect-x (at el 0)) 350)))

(test-case "sheets of several kinds: a row is as high as its highest, and each sheet in the middle of its column"
  (define setup (page-setup #:paper '(300 . 400) #:margins 50 #:sections (hash 'wide (page-setup #:paper '(400 . 300) #:margins 50) 'plain (page-setup #:paper '(300 . 400) #:margins 50))))
  (define d (let* ([text (string->rope "one\ntwo\nthree\nfour\n")])
              (rich-text text (for/fold ([p empty-property-set]) ([at '(7 13 18)] [name '(wide #f wide)]) (property-set-put p at (add1 at) 'section (or name 'plain))))))
  (define el (text-view (rich d) #:pages setup #:pages-across 2)) (define hl (show el #:width 1000 #:height 1000)) (rest! hl)
  (check-equal? (text-view-page-count el) 4)
  (define (rect-of word) (at el (caar (regexp-match-positions word (rope->string (rich-text-rope d))))))
  (define-values (one two three four) (apply values (map rect-of '("one" "two" "three" "four"))))
  (check-equal? (rect-y one) (rect-y two))
  (check-= (- (rect-y three) (rect-y one)) (+ 400 gap) 1)
  (check-equal? (rect-x one) (rect-x three)) (check-equal? (rect-x two) (rect-x four))
  (check-= (- (rect-x two) (rect-x one)) (+ 400 gap -50) 1))

(test-case "a change of the zoom keeps what a pinch is over, on the second sheet too"
  (define el (text-view (plain lines) #:pages paper #:pages-across 2 #:on-zoom (lambda (by) (set-property! el 'zoom (* by (property el 'zoom))))))
  (define hl (show el)) (rest! hl) (wheel! hl 2)
  (define-values (x y) (values 420 150))
  (define there (text-view-position-at el x y)) (check-equal? (text-view-page-at el there) 2)
  (root-gesture! (headless-root hl) 'pinch x y #:phase 'changed #:scale 3/2) (headless-frame! hl)
  (define now (at el there))
  (check-true (<= (rect-y now) (+ y 1)) (format "~a" now)) (check-true (>= (rect-bottom now) (- y 1))) (check-= (rect-x now) x 12))

;; ---- a row higher than a page -------------------------------------------------------------------------

(define tall-table
  (let ([text (string-join (for/list ([i 5]) (format "before ~a" i)) "\n")])
    (define d (rich-text (string->rope (string-append text "\n\nafter\n")) empty-property-set))
    (define-values (change _s) (insert-table d (add1 (string-length text)) (table-text (list '("Head" "Cost") (list (string-join (for/list ([i 60]) (format "w~a" i)) "\n") "x") '("last" "y")) #:heading-rows 1)))
    (let-values ([(new _back) (change-apply change d)]) new)))
(test-case "in a table's row that is higher than a page, an edit elsewhere moves nothing, wherever the view is"
  (for ([k '(1 2)])
    (define el (text-view (rich tall-table) #:pages paper #:pages-across k)) (define hl (show el #:height 160)) (rest! hl)
    (check-true (>= (text-view-page-count el) 4))
    (let loop ([n 0])      ; how many places it was at
      (define was (place el))
      (define (without-first l) (filter (lambda (s) (> (car s) 40)) l))
      (define before (without-first (seen el)))
      ;; a letter on the first line, above; undone again, which is another edit
      (define d (text-view-document el))
      (text-view-dispatch! el (make-transaction d #:changes '((0 0 "x")))) (headless-frame! hl)
      (check-equal? (map cdr (without-first (seen el))) (map cdr before) (format "~a across, from ~a" k was))
      (define d2 (text-view-document el))
      (text-view-dispatch! el (make-transaction d2 #:changes '((0 1 "")))) (headless-frame! hl)
      (check-equal? (place el) was)
      (wheel! hl 0.4)
      (if (equal? (place el) was) (check-true (> n 50) "it went over all of them") (loop (add1 n))))))

(test-case "after any edits and scrolling the view draws what one made afresh does at that place"
  (random-seed 5210)
  (define setup (page-setup #:paper '(260 . 220) #:margins 30 #:footer (lambda (n _count) (format "~a" n)) #:sections (hash 'annex (page-setup #:paper '(340 . 180) #:margins 25))))
  (for ([run 14])
    (define k (list-ref '(2 3 fit) (random 3)))
    (define d (doc (string-append* (for/list ([_ 16]) (some-text)))))
    (define el (text-view (rich d) #:pages setup #:pages-across k)) (define hl (show el #:width 800))
    (for ([step 12])
      (define n (editor-state-length (text-view-document el)))
      (case (random 6)
        [(0) (wheel! hl (- (random 40) 15) #:dx (- (random 9) 4))]
        [(1) (define at (random (add1 n))) (text-view-select! el at at) (key! hl 'enter 'meta)]
        [(2) (key! hl 'backspace)] [(3) (key! hl 'enter)]
        [(4) (define at (random (add1 n)))
             (define tr (rich-text-transaction (text-view-document el) (set-paragraph-attributes (state-rich-text (text-view-document el)) at at (hash 'section (list-ref '(annex #f) (random 2))))))
             (when tr (text-view-dispatch! el tr) (headless-frame! hl))]
        [else (key! hl #\x)])
      (define again (text-view (text-view-document el) #:pages setup #:pages-across k))
      (hash-set! (element-data again) 'view (text-view-state-of el))
      (show again #:width 800)
      (check-equal? (seen el) (seen again) (format "run ~a, step ~a, ~a across, ~a" run step k (place el))))))
