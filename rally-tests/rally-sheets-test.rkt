#lang racket/base
;; A text view on sheets of paper (rally #436): where its text is, what scrolls it, what a key and a press do there, its headers and footers, and the
;; same pages printed. What a page may hold is rally-page-layout-test.rkt's.
(require rackunit racket/list racket/match racket/string "random-text.rkt" (only-in "pixels.rkt" get-argb-pixels) (only-in "../rally/private/drawing/theme.rkt" theme-refine) (only-in "../rally/private/mechanisms/style.rkt" element-style) "../rally/private/base/text-lib.rkt" "../rally/private/base/rich-text.rkt" "../rally/private/base/geom.rkt"
         "../rally/private/drawing/gfx.rkt" "../rally/private/drawing/print-page.rkt" "../rally/private/drawing/shaped-text.rkt" (submod "../rally/private/drawing/gfx.rkt" recording) "../rally/private/elements/text-view.rkt" "../rally/private/host/headless.rkt" "../rally/private/mechanisms/page-layout.rkt"
         "../rally/private/mechanisms/accessibility.rkt" "../rally/private/tree/semantics.rkt" "../rally/private/mechanisms/text-view-state.rkt" "../rally/private/runtime/root.rkt" "../rally/private/theme/default.rkt" "../rally/private/tree/element-author.rkt"
         "../rally/private/windows/pages.rkt" (only-in "../rally/private/drawing/picture.rkt" picture-pixels) "../rally/private/tree/text-decoration.rkt" (only-in "../rally/private/elements/text/geometry.rkt" placed) (only-in "../rally/private/elements/text/bar.rkt" bar-place) "../rally/private/mechanisms/placed-text.rkt" (only-in "../rally/private/mechanisms/text-flow.rkt" flow-row-start))

(define-values (width height) (values 360 300))
(define gap 16)
(define paper (page-setup #:paper '(300 . 400) #:margins 50))
(define (rich text [properties empty-property-set]) (make-editor-state text #:properties properties #:extensions (list (history-extension) (rich-text-extension))))
(define lines (string-join (for/list ([i 100]) (format "line ~a" i)) "\n"))
(define many-words (string-join (for/list ([i 60]) (format "Paragraph ~a has enough words to go over more than one of the rows of a sheet as narrow as this." i)) "\n"))
(define (show el #:width [w width] #:height [h height])
  (define hl (make-headless el #:width w #:height h #:theme light-theme))
  (root-focus! (headless-root hl) el) (headless-frame! hl) hl)
(define (rest! hl)
  (define r (headless-root hl))
  (let loop ([n 0]) (define at (root-next-deadline r)) (cond [(> n 5000) (fail "it never rests")] [at (root-tick! r at) (headless-frame! hl) (loop (add1 n))])))
(define (key! hl key . mods) (root-key! (headless-root hl) 'key-down key #:mods mods) (headless-frame! hl))
(define (wheel! hl dy #:dx [dx 0]) (root-pointer! (headless-root hl) 'wheel 100 100 #:dy dy #:dx dx) (headless-frame! hl))
(define (click! hl x y) (for ([type '(pointer-down pointer-up)]) (root-pointer! (headless-root hl) type x y)) (headless-frame! hl))
(define (offset-of el line) (rope-line->offset (editor-state-text (text-view-document el)) line))
(define (says el) (rope->string (editor-state-text (text-view-document el))))
(define (caret el) (define-values (_a c) (text-view-selection el)) c)
(define (caret-y el pos) (define r (text-view-position-rect el pos)) (and r (rect-y r)))
(define (go! hl el page) (text-view-scroll-to-page! el page) (headless-frame! hl))

(test-case "the text is between the margins of its sheets, which are one below another"
  (define el (text-view (rich lines) #:pages paper))
  (define hl (show el))
  (define first-line (text-view-position-rect el 0))
  (check-= (rect-x first-line) (+ (floor (/ (- width 8 300) 2)) 50) 0 "the sheet is in the middle of what the scroll bar leaves")
  (check-true (<= (+ gap 50) (rect-y first-line) (+ gap 53)))
  (check-false (text-view-page-count el) "nobody waited for the others")
  (rest! hl)
  (define count (text-view-page-count el))
  (check-true (< 5 count 12))
  (define starts (for/list ([n (in-range 1 (add1 count))]) (go! hl el n) (for/first ([i (in-range 100)] #:when (= n (text-view-page-at el (offset-of el (add1 i))))) i)))
  (check-equal? (remove-duplicates starts) starts)
  (for ([n (in-range 1 count)] [i starts])   ; the last one is shown as far up as the text's end lets it
    (go! hl el n)
    (check-= (caret-y el (offset-of el (add1 i))) (rect-y first-line) 1 (format "page ~a starts where the first does" n))))

(test-case "scrolling goes over the desk evenly, down and up again, and the bar with it"
  (define el (text-view (rich lines) #:pages paper))
  (define hl (show el)) (rest! hl)
  (define total (+ gap (* (text-view-page-count el) (+ 400 gap))))
  (define (place) (define s (text-view-state-of el)) (list (text-view-state-top s) (text-view-state-offset s)))
  (define down (let loop ([l (list (place))]) (wheel! hl 0.3) (if (equal? (place) (car l)) l (loop (cons (place) l)))))
  (check-= (length down) (add1 (ceiling (/ (- total height) (* 0.3 16)))) (length down) "it ends")
  (define up (let loop ([l (list (place))]) (wheel! hl -0.3) (if (equal? (place) (car l)) l (loop (cons (place) l)))))
  (check-equal? (length up) (length down))
  (check-equal? (place) '(0 0)))

(test-case "an edit further up leaves what is in view where it is, also in the margin above a page"
  (define el (text-view (rich lines) #:pages paper))
  (define hl (show el)) (rest! hl)
  (go! hl el 4) (wheel! hl 1)
  (define at (offset-of el (for/first ([i (in-range 1 100)] #:when (= 4 (text-view-page-at el (offset-of el i)))) i)))
  (define y (caret-y el at))
  (text-view-dispatch! el (make-transaction (text-view-document el) #:changes (list (list 3 3 "abc"))))
  (headless-frame! hl)
  (check-equal? (caret-y el (+ at 3)) y))

(test-case "after one change in two paragraphs side by side at the text's start, keys and frames go on (#616)"
  (define el (text-view (rich "one two three\nEnd") #:pages paper))
  (define hl (show el)) (rest! hl)
  (text-view-dispatch! el (make-transaction (text-view-document el) #:changes '((4 8 "") (14 15 ""))))
  (headless-frame! hl) (rest! hl)
  (text-view-dispatch! el (make-transaction (text-view-document el) #:changes '((12 12 "x"))))
  (headless-frame! hl) (rest! hl)
  (check-equal? (says el) "one three\nndx")
  (check-equal? (text-view-page-count el) 1))

(test-case "a caret that goes to the next page is shown, with the page's upper edge"
  (define el (text-view (rich lines) #:pages paper))
  (define hl (show el)) (rest! hl)
  (for ([i 60]) (key! hl 'down) (define r (text-view-position-rect el (caret el)))
    (check-true (and r (<= 0 (rect-y r)) (<= (rect-bottom r) height)) (format "~a down" i)))
  (for ([i 60]) (key! hl 'up) (define r (text-view-position-rect el (caret el)))
    (check-true (and r (<= 0 (rect-y r)) (<= (rect-bottom r) height)) (format "~a up" i)))
  (check-equal? (caret el) 0)
  (check-true (>= (caret-y el 0) 50) "the first page's margin is there again"))

(test-case "a press beside the text of a page goes to the nearest place on that page"
  (define el (text-view (rich "a\nbb\nccc" ) #:pages paper))
  (define hl (show el #:height 900))
  (click! hl 60 380) (check-equal? (caret el) 5 "below its last line: that line's start, since the press is left of it")
  (click! hl 340 380) (check-equal? (caret el) 8)
  (click! hl 340 20) (check-equal? (caret el) 1 "in the upper margin"))

(test-case "a page break by its key; the same again takes it out, and undo too"
  (define d0 (rich "one\ntwo\nthree"))
  (define el (text-view d0 #:pages paper))
  (define hl (show el #:height 900))
  (text-view-select! el 4 4) (key! hl 'enter 'meta)
  (check-equal? (says el) "one\ntwo\nthree" "two starts a page as it is")
  (check-equal? (text-view-page-count el) 2)
  (check-equal? (map (lambda (p) (text-view-page-at el p)) '(0 3 4 8)) '(1 1 2 2))
  (key! hl 'enter 'meta) (check-equal? (text-view-page-count el) 1)
  (key! hl #\z 'meta) (check-equal? (text-view-page-count el) 2)
  (key! hl #\z 'meta) (check-equal? (text-view-page-count el) 1)
  (text-view-select! el 1 1) (key! hl 'enter 'meta)
  (check-equal? (says el) "o\nne\ntwo\nthree")
  (check-equal? (list (caret el) (text-view-page-at el 1) (text-view-page-at el 2)) '(2 1 2))
  ;; not where there are no pages, nor in a text that is only read
  (define plain (text-view d0)) (show plain) (check-false (text-view-run! plain 'page-break))
  (define only-read (text-view d0 #:pages paper #:read-only? #t)) (show only-read) (check-false (text-view-run! only-read 'page-break))
  (define no-rich (text-view (text-document "a") #:pages paper)) (show no-rich) (check-false (text-view-run! no-rich 'page-break)))

(test-case "a sheet wider than the view scrolls sideways, and to the caret"
  (define el (text-view (rich "a long line that takes up all of it, up to the other margin") #:pages paper))
  (define hl (show el #:width 200))
  (define (x) (rect-x (or (text-view-position-rect el 0) (rect -1000 0 0 0))))
  (check-= (x) (+ gap 50) 0)
  (wheel! hl 0 #:dx 2) (check-= (x) (- (+ gap 50) 32) 0)
  (wheel! hl 0 #:dx 100) (check-= (x) (- (+ gap 50) (- (+ 300 gap gap) (- 200 8))) 0)
  (text-view-select! el 0 0) (headless-frame! hl) (check-true (<= 0 (x) 200))
  (key! hl 'end) (define r (text-view-position-rect el (caret el) 'before)) (check-true (<= 0 (rect-x r) 192)))

(define (flatten-nodes nodes) (append-map (lambda (n) (cons n (flatten-nodes (filter accessibility-node? (accessibility-node-children n))))) nodes))
(test-case "headers and footers say the page and the count, are told of, and one that is a rich text keeps its looks"
  (define told '())
  (define setup (page-setup #:paper '(300 . 400) #:margins 50 #:header (lambda (n count) (and (> n 1) (rich-text (string->rope "Memo\n") (property-set-put empty-property-set 0 4 'bold #t))))
                            #:footer (lambda (n count) (format "~a of ~a" n count))))
  (define el (text-view (rich lines) #:pages setup #:on-pages (lambda (n) (set! told (cons n told)))))
  (define hl (show el #:height 900)) (rest! hl)
  (define count (text-view-page-count el))
  (check-equal? told (list count))
  (define (labels) (for/list ([n (flatten-nodes (accessibility-nodes el))] #:when (eq? (accessibility-node-role n) 'label)) (accessibility-node-name n)))
  (check-equal? (labels) (list (format "1 of ~a" count) "Memo" (format "2 of ~a" count) "Memo" (format "3 of ~a" count)))
  ;; an edit that makes a page more
  (text-view-select! el 0 0) (key! hl 'enter 'meta) (text-view-run! el 'new-line) (key! hl 'enter 'meta) (rest! hl)
  (check-equal? (car told) (text-view-page-count el))
  (check-equal? (length told) (length (remove-duplicates told))))

(test-case "pages on and off keep the text, the caret and what undo knows"
  (define el (text-view (rich lines) #:pages paper))
  (define hl (show el))
  (text-view-select! el 200 200) (key! hl #\x)
  (set-property! el 'pages #f) (headless-frame! hl)
  (check-equal? (caret el) 201) (check-false (text-view-page-count el)) (check-false (text-view-page-at el 3))
  (set-property! el 'pages paper) (headless-frame! hl)
  (key! hl #\z 'meta) (check-equal? (says el) lines))

;; the texts a page draws, in order
(define (texts-of page)
  (define g (make-gfx (print-page-width page) (print-page-height page) 1))
  ((print-page-draw page) g)
  (let loop ([ops (recorded g)])
    (append-map (match-lambda
                  [(vector 'text shaped _ ...) (list (string-append* (map styled-run-text (shaped-text-runs shaped))))]
                  [(vector 'translate _ _ inner) (loop inner)]
                  [(vector 'clip _ _ _ _ inner) (loop inner)]
                  [(vector 'transform _ _ _ _ _ inner) (loop inner)]
                  [_ '()])
                ops)))
(test-case "each line of a page is drawn on it once, and printed on the page that shows it"
  (define d (rich lines))
  (define setup (page-setup #:paper '(300 . 400) #:margins 50 #:footer (lambda (n count) (format "p~a/~a" n count))))
  (define pages (paginate-text d setup))
  (define el (text-view d #:pages setup)) (define hl (show el #:height 100)) (rest! hl)
  (check-equal? (length pages) (text-view-page-count el))
  (for ([p pages]) (check-equal? (list (print-page-width p) (print-page-height p)) '(300 400)))
  (define printed (map texts-of pages))
  (check-equal? (append-map (lambda (l) (filter (lambda (t) (string-prefix? t "line")) l)) printed) (string-split lines "\n"))
  (for ([l printed] [n (in-naturals 1)])
    (check-not-false (member (format "p~a/~a" n (length pages)) l))
    (check-equal? n (text-view-page-at el (offset-of el (add1 (string->number (cadr (string-split (car l))))))) "the same page as on the screen")))

(test-case "after any edits and scrolling the view draws what one made afresh does at that place"
  (random-seed 4360)
  (define footer (page-setup #:paper '(260 . 220) #:margins 30 #:footer (lambda (n count) (format "~a" n))))
  (for ([run 12])
    (define d (doc (string-append* (for/list ([_ 12]) (some-text)))))
    (define el (text-view (rich (rope->string (rich-text-rope d)) (rich-text-properties d)) #:pages footer))
    (define hl (show el))
    (for ([step 12])
      (case (random 5)
        [(0) (wheel! hl (- (random 40) 15))]
        [(1) (define n (editor-state-length (text-view-document el))) (define at (random (add1 n))) (text-view-select! el at at) (key! hl 'enter 'meta)]
        [(2) (key! hl 'backspace)]
        [(3) (key! hl 'enter)]
        [else (key! hl #\x)])
      (define s (text-view-state-of el))
      (define (tops v) (for/list ([l (placement-lines (placed v))]) (list (flow-row-start (placed-line-line l)) (placed-line-top l))))
      (define again (text-view (text-view-document el) #:pages footer))
      (hash-set! (element-data again) 'view s)
      (show again)
      (check-equal? (tops el) (tops again) (format "run ~a, step ~a, ~a" run step (list (text-view-state-top s) (text-view-state-offset s)))))))

;; ---- the size of the sheets (#524, #521) --------------------------------------------------------------

(define (first-letters el) (for/list ([l (placement-lines (placed el))]) (flow-row-start (placed-line-line l))))

(test-case "a zoom draws the sheets larger: every line and page ends where it does at 1, and all places go along (#521)"
  (define-values (z w h) (values 3/2 540 450))
  (define el (text-view (rich many-words) #:pages paper))
  (define large (text-view (rich many-words) #:pages paper #:zoom z))
  (define hl (show el)) (define hl2 (show large #:width w #:height h)) (rest! hl) (rest! hl2)
  (check-equal? (text-view-page-count large) (text-view-page-count el))
  (for ([page '(1 3 5)])
    (go! hl el page) (go! hl2 large page)
    (define at (text-view-state-top (text-view-state-of large)))
    (check-equal? at (text-view-state-top (text-view-state-of el)))
    (define shared (filter (lambda (p) (memv p (first-letters large))) (first-letters el)))
    (check-true (> (length shared) 5))
    (define-values (dx dy) (let ([a (text-view-position-rect el (car shared))] [b (text-view-position-rect large (car shared))])
                             (values (- (rect-x b) (* z (rect-x a))) (- (rect-y b) (* z (rect-y a))))))
    (for ([p (append shared (map (lambda (p) (+ p 7)) shared))])
      (define a (text-view-position-rect el p)) (define b (text-view-position-rect large p))
      (when (and a b)
        (check-= (rect-y b) (+ dy (* z (rect-y a))) 0.01) (check-= (rect-x b) (+ dx (* z (rect-x a))) 0.01)
        (check-= (rect-h b) (* z (rect-h a)) 0.01)
        ;; what a person presses and what a program asks are the same place
        (check-equal? (text-view-position-at large (+ (rect-x b) 0.1) (+ (rect-y b) (/ (rect-h b) 2))) p)
        (when (< 5 (rect-y b) (- h 25))
          (click! hl2 (+ (rect-x b) 0.1) (+ (rect-y b) (/ (rect-h b) 2)))
          (check-equal? (caret large) p)))))
  ;; what assistive technology is told
  (define runs (text-content-runs ((semantics-text-runs (element-semantics large)))))
  (for ([r runs])
    (define told (text-run-bounds r)) (define seen (text-view-position-rect large (text-run-start r)))
    (check-= (rect-y told) (rect-y seen) 0.01) (check-= (rect-h told) (rect-h seen) 0.01)))

(test-case "at every zoom a table has all of its lines, each as wide wherever it is"
  (define d0 (rich "above\nbelow"))
  (define-values (c _s) (insert-table (state-rich-text d0) 6 (table-text (for/list ([r 7]) (for/list ([c 3]) (if (and (= c 1) (odd? r)) "two lines of words" "x"))) #:lines '((3 "#ff0000") (1 "#ff0000")))))
  (define d (apply-transaction d0 (rich-text-transaction d0 c)))
  (for ([z (in-list '(1/2 2/3 3/4 1 5/4 3/2 2))])
    (define hl (show (text-view d #:pages (page-setup #:paper '(300 . 400) #:margins 20) #:zoom z) #:width 700 #:height 900))
    (define-values (w h) (values 700 900))
    (define bs (make-bytes (* 4 w h))) (get-argb-pixels (headless-picture hl) 0 0 w h bs)
    (define (red? x y) (define i (* 4 (+ x (* y w)))) (and (> (bytes-ref bs (+ i 1)) 200) (< (bytes-ref bs (+ i 2)) 60)))
    ;; how thick each line is that a way through the picture crosses
    (define (crossed at n) (filter (lambda (k) (> k 0)) (for/fold ([out '(0)] #:result (reverse out)) ([i (in-range n)]) (if (at i) (cons (add1 (car out)) (cdr out)) (if (zero? (car out)) out (cons 0 out))))))
    ;; a column with letters in it has other pixels, and none that are red
    (define x (for/first ([x (in-range w)] #:when (let ([n (length (crossed (lambda (y) (red? x y)) h))]) (> n 1))) x))
    (define across (crossed (lambda (y) (red? (+ x (ceiling (* 8 z))) y)) h))
    (check-equal? (length across) 8 (format "at ~a: ~a" z across))
    (check-equal? (length (remove-duplicates (cdr (reverse (cdr across))))) 1 (format "at ~a: ~a" z across))
    (check-equal? (first across) (last across) (format "at ~a: ~a" z across))))

(test-case "a change of the zoom keeps the text's place, and what a pinch is over (#521)"
  (define el (text-view (rich many-words) #:pages paper #:on-zoom (lambda (by) (set-property! el 'zoom (* by (property el 'zoom))))))
  (define hl (show el)) (rest! hl) (go! hl el 3)
  (define y 200) (define at (text-view-position-at el 150 y))
  (define was (text-view-position-rect el at))
  (root-gesture! (headless-root hl) 'pinch 150 y #:phase 'changed #:scale 2) (headless-frame! hl)
  (check-equal? (property el 'zoom) 2)
  (define now (text-view-position-rect el at))
  (check-true (<= (rect-y now) (+ y 1)) (format "~a" now)) (check-true (>= (rect-bottom now) (- y 1)))
  (check-= (rect-h now) (* 2 (rect-h was)) 0.01)
  (check-= (rect-x now) 150 12 "and across"))

(test-case "a point of paper may be more than a pixel of the view: it prints at the true size, on the pages that the view shows (#524)"
  (define setup (page-setup #:paper '(300 . 400) #:margins 50 #:scale 4/3))
  (check-equal? (list (page-setup-width setup) (page-setup-height setup) (page-setup-margins setup) (page-setup-scale setup)) '(300 400 (50 50 50 50) 4/3))
  (define d (rich many-words))
  (define el (text-view d #:pages setup)) (define hl (show el #:width 460 #:height 600)) (rest! hl)
  (check-= (rect-x (text-view-position-rect el 0)) (+ (floor (/ (- 460 8 400) 2)) 200/3) 1)
  (define pages (paginate-text d setup))
  (check-equal? (length pages) (text-view-page-count el))
  (check-true (< (length pages) (length (paginate-text d (page-setup #:paper (quote (300 . 400)) #:margins 50)))) "more of the text is on a sheet that has more pixels")
  (for ([p pages] [n (in-naturals 1)])
    (check-equal? (list (print-page-width p) (print-page-height p)) '(300 400))
    (define g (make-gfx 300 400 1)) ((print-page-draw p) g)
    (match (recorded g) [(list (vector 'transform 0 0 0 3/4 3/4 _)) (void)] [other (fail (format "~s" other))])
    ;; the last paragraph drawn on it starts there
    (check-equal? n (text-view-page-at el (caar (regexp-match-positions (regexp-quote (last (texts-of p))) many-words))))))

(test-case "larger sheets are repainted where they change, as they are when all is painted"
  (define el (text-view (rich many-words) #:pages paper #:zoom 5/4))
  (define hl (show el #:width 480 #:height 400)) (rest! hl)
  (for ([k (list #\x 'enter 'down 'backspace)] [_ 4]) (key! hl k))
  (define bits (headless-picture hl))
  (define again (text-view (text-view-document el) #:pages paper #:zoom 5/4))
  (hash-set! (element-data again) 'view (text-view-state-of el))
  (define hl2 (show again #:width 480 #:height 400)) (rest! hl2)
  (define (pixels p) (let-values ([(_w _h bytes) (picture-pixels p)]) bytes))
  (check-true (equal? (pixels bits) (pixels (headless-picture hl2)))))

(define (table-doc table) (define d (rich "above\nbelow")) (define-values (change _sel) (insert-table (state-rich-text d) 6 table)) (apply-transaction d (rich-text-transaction d change)))
(define (fills-in ops)
  (append-map (match-lambda [(vector 'fill-rect color _ ...) (list color)] [(vector (or 'translate 'clip 'transform 'round-clip) _ ... (? list? inner)) (fills-in inner)] [_ '()]) ops))
(test-case "where a table has no line one who edits it sees a faint one, which is not printed (#532)"
  (define d (table-doc (table-text '(("one" "two") ("three" "four")) #:lines '(none none))))
  (define (seen . changes)
    (define el (text-view d #:pages paper)) (for ([c changes]) (set-property! el (car c) (cdr c)))
    (define hl (show el)) (rest! hl)
    (let-values ([(_w _h bytes) (picture-pixels (headless-picture hl))]) bytes))
  (check-true (> (for/sum ([a (in-bytes (seen))] [b (in-bytes (seen '(read-only? . #t)))]) (if (= a b) 0 1)) 1000) "far more than the caret")
  (define (printed d) (define p (first (paginate-text d paper))) (define g (make-gfx 300 400 1)) ((print-page-draw p) g) (length (remove* '("white") (fills-in (recorded g)))))
  (define bare (printed (rich "above\nbelow")))
  (check-equal? (printed d) bare)
  (check-equal? (printed (table-doc (table-text '(("one" "two") ("three" "four"))))) (+ bare 12)))

(test-case "the rows that head a table are painted on each of its sheets, and only the first are places in the text (#521)"
  (define d (table-doc (table-text (cons '("Head" "Cost") (for/list ([i 60]) (list (format "row ~a" i) "x"))) #:heading-rows 1)))
  (define pages (paginate-text d paper))
  (check-true (> (length pages) 2))
  (for ([p pages]) (check-equal? (count (lambda (s) (equal? s "Head")) (texts-of p)) 1))
  (define el (text-view d #:pages paper)) (define hl (show el)) (rest! hl)
  (define heading (car (regexp-match-positions "Head" (says el))))
  (go! hl el 2)
  (check-false (text-view-position-rect el (car heading)) "it is on the first sheet, out of sight")
  (define first-there (for/first ([i 60] #:when (= 2 (text-view-page-at el (caar (regexp-match-positions (format "row ~a\n" i) (says el)))))) (caar (regexp-match-positions (format "row ~a\n" i) (says el)))))
  (define at (text-view-position-rect el first-there))
  (check-true (> (rect-y at) (+ gap 50 15)) "below the head")
  (define again-y (+ gap 50 8))
  (define cells (filter (lambda (n) (eq? (accessibility-node-role n) 'cell)) (flatten-nodes (accessibility-nodes el))))
  (check-true (pair? cells)) (check-false (member "Head" (map accessibility-node-name cells)))
  ;; a press on the head there goes to the row below it, and nothing scrolls away
  (click! hl (rect-x at) again-y)
  (check-equal? (caret el) first-there) (check-equal? (caret-y el first-there) (rect-y at))
  ;; up goes to the page before
  (key! hl 'up) (check-equal? (text-view-page-at el (caret el)) 1)
  ;; the whole desk evenly, down and up
  (define (place) (define s (text-view-state-of el)) (cons (text-view-state-top s) (text-view-state-offset s)))
  (go! hl el 1)
  (define down (let loop ([l (list (place))]) (wheel! hl 0.3) (if (equal? (place) (car l)) l (loop (cons (place) l)))))
  (define up (let loop ([l (list (place))]) (wheel! hl -0.3) (if (equal? (place) (car l)) l (loop (cons (place) l)))))
  (check-equal? (length down) (length up)) (check-equal? (place) '(0 . 0)))
(test-case "a line closes a table where a page ends in it, and where one goes on with a row"
  (define d (table-doc (table-text (list (list (string-join (for/list ([i 60]) (format "w~a" i)) "\n") "x")))))
  (define pages (paginate-text d paper))
  (check-true (>= (length pages) 3))
  (define (across p)     ; how many lines as wide as the table there are, by where they are
    (define g (make-gfx 300 400 1)) ((print-page-draw p) g)
    (let loop ([ops (recorded g)])
      (append-map (match-lambda [(vector 'fill-rect _ _ y w 1 _ ...) (if (and (> w 90) (<= 0 y 400)) (list (round y)) '())] [(vector (or 'translate 'clip 'transform) _ ... (? list? inner)) (loop inner)] [_ '()]) ops)))
  (define middle (remove-duplicates (across (second pages))))
  (check-equal? (length middle) 2) (check-= (apply min middle) 50 1) (check-true (< 300 (apply max middle) 351)))
(test-case "a change in a table's head is painted wherever the head is"
  (define d (table-doc (table-text (cons '("Head" "Cost") (for/list ([i 60]) (list (format "row ~a" i) "x"))) #:heading-rows 1)))
  (define el (text-view d #:pages paper)) (define hl (show el #:height 700)) (rest! hl)
  (define (pixels hl) (let-values ([(_w _h bytes) (picture-pixels (headless-picture hl))]) bytes))
  (text-view-select! el 10 10) (key! hl #\Z) (rest! hl)
  (define again (text-view (text-view-document el) #:pages paper))
  (hash-set! (element-data again) 'view (text-view-state-of el))
  (define hl2 (show again #:height 700)) (rest! hl2)
  (check-true (equal? (pixels hl) (pixels hl2))))

(test-case "a header has a left, a middle and a right part, each with its looks, on one line (#521)"
  (define dot (inline-image (render-picture 30 20 (lambda (g) (fill-rect! g "red" 0 0 30 20))) #:description "Logo"))
  (define logo (make-editor-state "x" #:extensions (list (decoration-provider 'logo (lambda (_state) (decoration-set (list (replace-range 0 1 dot))))))))
  (define (setup right) (page-setup #:paper '(300 . 400) #:margins 50 #:header (lambda (n count) (page-line #:left logo #:middle "Title" #:right (right n)))))
  (define (header right)
    (define el (text-view (rich lines) #:pages (setup right))) (define hl (show el #:height 420)) (rest! hl)
    (for/list ([n (flatten-nodes (accessibility-nodes el))] #:when (member (accessibility-node-name n) '("x" "Title" "Page 1"))) (cons (accessibility-node-name n) (accessibility-node-bounds n))))
  (define parts (header (lambda (n) (rich-text (string->rope (format "Page ~a" n)) (property-set-put empty-property-set 0 4 'bold #t)))))
  (check-equal? (map car parts) '("x" "Title" "Page 1"))
  (define left (+ (floor (/ (- width 8 300) 2)) 50))
  (define-values (logo-at title page) (apply values (map cdr parts)))
  (check-= (rect-x logo-at) left 0.5) (check-= (rect-w logo-at) 30 0.5)
  (check-= (+ (rect-x title) (/ (rect-w title) 2)) (+ left 100) 0.5)
  (check-= (+ (rect-x page) (rect-w page)) (+ left 200) 0.5)
  ;; what does not fit beside the others wraps in its share
  (define long (cdr (third (header (lambda (n) (string-append "Page 1")))))) (check-= (+ (rect-x long) (rect-w long)) (+ left 200) 0.5)
  (define pages (paginate-text (rich lines) (setup (lambda (n) many-words))))
  (check-true (> (length (filter (lambda (t) (string-contains? many-words t)) (texts-of (first pages)))) 1))
  (define small (page-setup #:paper '(300 . 400) #:margins 50 #:footer (lambda (n count) (page-line #:right (format "~a/~a" n count)))))
  (check-equal? (last (texts-of (last (paginate-text (rich lines) small)))) (let ([n (length pages)]) (format "~a/~a" n n)))
  (check-equal? (page-line-left (page-line #:left "a")) "a") (check-false (page-line-right (page-line #:left "a"))))

;; where a table has no lines, those who edit see faint ones, in a color of the style's own
(test-case "the faint lines of a table without any are where its text is edited: not in a header, a view to read or on paper (#628)"
  (define (with-table heading-rows)
    (define st (table-text (for/list ([i 40]) (list (format "row ~a" i) "b")) #:lines '(none none) #:heading-rows heading-rows))
    (define-values (change _sel) (insert-table (rich-text (string->rope "") empty-property-set) 0 st))
    (let-values ([(d _back) (change-apply change (rich-text (string->rope "") empty-property-set))]) d))
  (define theme (theme-refine light-theme 'text-view (element-style #:for text-view [#:part table-guide border "#ff00ff"])))
  (define (guides el)
    (define hl (make-headless el #:width width #:height 900 #:theme theme))
    (headless-frame! hl) (rest! hl)
    (define px (make-bytes (* 4 width 900)))
    (get-argb-pixels (headless-picture hl) 0 0 width 900 px)
    (for/sum ([i (in-range 0 (bytes-length px) 4)]) (if (and (> (bytes-ref px (+ i 1)) 240) (< (bytes-ref px (+ i 2)) 20) (> (bytes-ref px (+ i 3)) 240)) 1 0)))
  (define d (with-table 1))
  (define in-table (rich (rope->string (rich-text-rope d)) (rich-text-properties d)))
  (check-true (> (guides (text-view in-table #:pages paper)) 1000))
  (check-equal? (guides (text-view in-table #:pages paper #:read-only? #t)) 0)
  (check-equal? (guides (text-view (rich "text") #:pages (page-setup #:paper '(300 . 400) #:margins 50 #:header (lambda (n count) (rich-text (string->rope "a\nb\n\n\n")
                                     (rich-text-properties (let-values ([(change _s) (insert-table (rich-text (string->rope "") empty-property-set) 0 (table-text '(("a" "b")) #:lines '(none none)))])
                                                             (let-values ([(d _b) (change-apply change (rich-text (string->rope "") empty-property-set))]) d))))))))
                0))

(test-case "a page break in a paragraph: the caret goes over it both ways, a row ends at it in a view without pages, and it is printed as it is shown (#611)"
  (define text "one\ntwo\fthree and more\nfour\f")
  (define broken (for/fold ([ps empty-property-set]) ([m (regexp-match-positions* #rx"\f" text)]) (property-set-put ps (car m) (cdr m) 'page-break #t)))
  (define d (rich text broken))
  (define el (text-view d #:pages paper)) (define hl (show el #:height 900)) (rest! hl)
  (check-equal? (text-view-page-count el) 3)
  (check-equal? (for/list ([p '(0 5 8 20 26)]) (text-view-page-at el p)) '(1 1 2 2 2))
  (check-equal? (text-view-page-at el (string-length text)) 3 "the text's end is on the page behind the last break")
  (define (walk key from) (text-view-select! el from from) (let loop ([seen (list from)]) (key! hl key) (if (= (caret el) (car seen)) (reverse seen) (loop (cons (caret el) seen)))))
  (define n (string-length text))
  (check-equal? (walk 'right 0) (range (add1 n))) (check-equal? (walk 'left n) (reverse (range (add1 n))))
  (text-view-select! el 5 5) (key! hl 'down) (check-equal? (text-view-page-at el (caret el)) 2)
  (key! hl 'up) (check-equal? (text-view-page-at el (caret el)) 1)
  (text-view-select! el 8 8) (check-= (rect-x (text-view-position-rect el 8)) (rect-x (text-view-position-rect el 0)) 0.01)
  (check-equal? (map texts-of (paginate-text d paper)) '(("one" "two\u200B") ("three and more" "four\u200B") ("")))
  ;; without the break it is one line again, and typing beside it makes no other
  (key! hl #\x) (rest! hl) (check-equal? (text-view-page-count el) 3)
  (text-view-select! el 8 8) (key! hl 'backspace) (rest! hl)
  (check-equal? (text-view-page-count el) 2) (check-equal? (says el) "one\ntwoxthree and more\nfour\f")
  (set-property! el 'pages #f) (headless-frame! hl)
  (define plain (text-view d)) (define phl (show plain #:height 400))
  (check-true (> (rect-y (text-view-position-rect plain 8)) (rect-y (text-view-position-rect plain 7)))))

;; #610
(test-case "a page that is printed has no scroll bar, and a view that shows the same has one"
  (define d (rich many-words))
  (define (beside bits wide from) (define-values (w h px) (picture-pixels bits)) (for*/sum ([y h] [x (in-range from w)]) (define i (* 4 (+ x (* w y)))) (if (and (> (bytes-ref px (+ i 3)) 0) (< (bytes-ref px i) 250)) 1 0)))
  (define pages (paginate-text d paper))
  (check-true (> (length pages) 1))
  (for ([p pages]) (check-equal? (beside (render-picture 300 400 (print-page-draw p)) 300 270) 0))
  (define el (text-view d #:pages paper)) (define hl (show el)) (rest! hl)
  (check-not-false (bar-place el)))
