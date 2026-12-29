#lang racket/base
;; Pages of one text that differ: sections with paper, margins, headers and numbers of their own (rally #621), and headers and footers that move only the
;; text of their own page (rally #629). What all pages have is rally-page-layout-test.rkt's and rally-sheets-test.rkt's.
(void (putenv "RALLY_HOST" "headless"))
(require rackunit racket/list racket/match racket/string "random-text.rkt" "../rally/private/base/text-lib.rkt" "../rally/private/base/rich-text.rkt" "../rally/private/base/geom.rkt"
         "../rally/private/mechanisms/text-flow.rkt" "../rally/private/mechanisms/flow-heights.rkt" "../rally/private/mechanisms/page-layout.rkt" "../rally/private/mechanisms/placed-text.rkt"
         "../rally/private/mechanisms/text-view-state.rkt" "../rally/private/mechanisms/accessibility.rkt" "../rally/private/tree/text-decoration.rkt" "../rally/private/tree/element-author.rkt"
         "../rally/private/drawing/gfx.rkt" (submod "../rally/private/drawing/gfx.rkt" recording) "../rally/private/drawing/print-page.rkt" "../rally/private/drawing/shaped-text.rkt"
         "../rally/private/elements/text-view.rkt" (only-in "../rally/private/elements/text/geometry.rkt" placed) "../rally/private/host/headless.rkt" "../rally/private/runtime/root.rkt"
         "../rally/private/theme/default.rkt" "../rally/private/windows/pages.rkt" "../rally/private/windows/print.rkt" (only-in "../rally/private/windows/window.rkt" run-host-step!))

;; ---- the pages of a flow ----------------------------------------------------------------------------

(define (never) #f)
(define (page-info->list i) (list (page-info-number i) (page-info-sheet i) (page-info-section i) (page-info-section-page i) (page-info-section-count i)))
(define (plan-for d setup [high #f]) (page-plan (sections-in (rich-text-rope d) (rich-text-properties d) setup) high (and high 'one) #f))
(define (flow-in d setup [sources '()]) (flow-of d sources #:width (sections-widths (sections-in (rich-text-rope d) (rich-text-properties d) setup))))
(define (all-pages h f plan) (define p (make-paged h plan)) (paged-measure! p f never) p)
(define (afresh f plan) (all-pages (make-flow-heights f) f plan))
;; all that is to be known of the pages: where each starts, and what page it is
(define (facts p)
  (for/list ([n (paged-count p)])
    (define-values (pos off skip) (paged-mark p n))
    (define i (paged-info p n))
    (list pos off skip (paged-top p n) (paged-room p n) (paged-above p n) (page-info-number i) (page-info-section i) (page-info-section-page i) (page-info-section-count i))))
(define (lines-of p f n)
  (for/list ([l (placement-lines (placement f (paged-rows p f n)))] #:when (placed-line-in-sight? l))
    (list (flow-row-start (placed-line-line l)) (placed-line-top l) (+ (placed-line-top l) (placed-line-height l)))))
;; a text of paragraphs, each a string or (cons string name), which starts a section
(define (sectioned . paragraphs)
  (for/fold ([d (doc (string-append* (map (lambda (p) (string-append (if (pair? p) (car p) p) "\n")) paragraphs)))] [at 0] #:result d) ([p paragraphs])
    (define end (+ at (string-length (if (pair? p) (car p) p))))
    (values (if (pair? p) (put-property d end (add1 end) 'section (cdr p)) d) (add1 end))))
(define wide (page-setup #:paper '(400 . 200) #:margins 20))
(define tall (page-setup #:paper '(240 . 300) #:margins 20 #:sections (hash 'annex wide 'body (page-setup #:paper '(240 . 300) #:margins 20 #:first-number 7))))

(test-case "a section starts a page, on paper of its own, and goes on to the next one"
  (define d (sectioned "a" "b" '("c" . annex) "d" '("e" . body) "f"))
  (define p (afresh (flow-in d tall) (plan-for d tall)))
  (check-equal? (for/list ([n (paged-count p)]) (page-info->list (paged-info p n))) '((1 1 #f 1 1) (2 2 annex 1 1) (7 3 body 1 1)))
  (check-equal? (map car (facts p)) '(0 4 8))
  (check-equal? (for/list ([n 3]) (page-setup-width (paged-page-setup p n))) '(240 400 240))
  (check-equal? (for/list ([n 3]) (paged-above p n)) '(0 300 500)) (check-equal? (paged-high p) 800))

(test-case "a name that has no pages starts nothing, two sections of one name are two, and the first may start with the text"
  (define (starts . paragraphs) (define d (apply sectioned paragraphs)) (for/list ([s (sections-in (rich-text-rope d) (rich-text-properties d) tall)]) (cons (section-start s) (section-name s))))
  (check-equal? (starts "a" '("b" . other) "c") '((0 . #f)))
  (check-equal? (starts '("a" . annex) "b" '("c" . annex)) '((0 . annex) (4 . annex)))
  (check-equal? (starts "a" '("" . annex) '("" . annex) "b") '((0 . #f) (2 . annex) (3 . annex)) "empty paragraphs, whose breaks are one range"))

(test-case "a section starts with a table, and not inside one"
  (define (with-table row column)
    (define-values (c _s) (insert-table (doc "a\nb\n") 2 (table-text '(("1" "2") ("3" "4")))))
    (define-values (d _b) (change-apply c (doc "a\nb\n")))
    (define end (text-table-cell-to (text-table-cell-ref (text-table-at d 2) row column)))
    (define e (put-property d end (add1 end) 'section 'annex))
    (for/list ([s (sections-in (rich-text-rope e) (rich-text-properties e) tall)]) (section-start s)))
  (check-equal? (with-table 0 0) '(0 2)) (check-equal? (with-table 0 1) '(0)) (check-equal? (with-table 1 0) '(0)))

(test-case "rows are as long as the paper of their section is wide, and a table too"
  (define words (string-join (for/list ([i 60]) "word") " "))
  (define d (sectioned words (cons words 'annex) (cons words 'body)))
  (define f (flow-in d tall))
  (define (right line) (apply max (for/list ([r (rows f)] #:when (= line (rope-offset->line (text-flow-text f) (flow-row-start r)))) (flow-row-right r))))
  (check-true (<= 150 (right 1) 200)) (check-true (<= 300 (right 2) 360)) (check-equal? (right 1) (right 3)))

(test-case "a change of one section's paper lays that one out again, and heights are those of a text laid out afresh"
  (define words (string-join (for/list ([i 60]) "word") " "))
  (define d (sectioned "first" words (cons words 'annex) words (cons words 'body) words))
  (define (heights-of setup) (make-flow-heights (flow-in d setup)))
  (define h (heights-of tall)) (heights-measure! h never)
  (define other (page-setup #:paper '(240 . 300) #:margins 20 #:sections (hash 'annex (page-setup #:paper '(300 . 200) #:margins 20) 'body (hash-ref (page-setup-sections tall) 'body))))
  (define next (flow-heights-next h (flow-in d other)))
  (check-true (heights-known-in? next 0 5) "the first section holds") 
  (heights-measure! next never)
  (define fresh (heights-of other)) (heights-measure! fresh never)
  (check-equal? (heights-total next) (heights-total fresh)))

;; ---- how high a header is ---------------------------------------------------------------------------

(define (header-of high) (lambda (side setup number count info) (if (eq? side 'header) (high number info) 0)))
(define letter (page-setup #:paper '(240 . 300) #:margins 40 #:header (lambda (n count) "unread") #:header-distance 10))
(test-case "a header that needs more than its margin moves the text of its own page, and of no other"
  (define d (apply sectioned (for/list ([i 80]) (format "line ~a" i))))
  (define f (flow-in d letter))
  (define plain (afresh f (plan-for d letter)))
  (define p (afresh f (plan-for d letter (header-of (lambda (n _info) (if (= n 1) 100 20))))))
  (check-equal? (for/list ([n 3]) (paged-top p n)) '(110 40 40))
  (check-equal? (for/list ([n 3]) (paged-room p n)) '(150 220 220))
  (check-true (<= (paged-count p) (add1 (paged-count plain))) "one page more at the most")
  (check-equal? (length (lines-of p f 1)) (length (lines-of plain f 1)))
  (for ([l (lines-of p f 0)]) (check-true (<= (caddr l) 150)))
  ;; a quarter of the page is left for the text
  (check-equal? (paged-room (afresh f (plan-for d letter (header-of (lambda (_n _info) 1000)))) 0) 55))

(test-case "after any edits the pages of a text with sections and high headers are those of the text laid out afresh"
  (random-seed 621)
  (define (edited d)
    (define t (rich-text-rope d))
    (define end (rope-line-end t (rope-offset->line t (random (add1 (rope-length t))))))
    (if (and (< end (rope-length t)) (= 0 (random 3)))
        (values (put-property d end (add1 end) 'section (list-ref '(annex body other #f) (random 4))) #f)
        (random-edit d)))
  (define setups
    (for/list ([number '(#f 3)] [w '(400 300)])
      (page-setup #:paper '(240 . 140) #:margins 20 #:header void #:header-distance 5 #:sections (hash 'annex (page-setup #:paper (cons w 120) #:margins 10 #:header void #:header-distance 5) 'body (page-setup #:paper '(240 . 160) #:margins 20 #:first-number number)))))
  (define high (header-of (lambda (n info) (+ 10 (* 13 (modulo n 3)) (* 7 (page-info-section-page info))))))
  (for ([run 40])
    (define d0 (doc (string-append* (for/list ([_ 20]) (some-text)))))
    (define-values (f0 plan0) (values (flow-in d0 (car setups)) (plan-for d0 (car setups) high)))
    (define h0 (make-flow-heights f0))
    (for/fold ([d d0] [h h0] [p (all-pages h0 f0 plan0)] #:result (void)) ([step 14])
      (define-values (d* c) (edited d))
      (define setup (list-ref setups (if (= 0 (random 10)) 1 0)))
      (define f (flow-in d* setup))
      (define h* (if c (flow-heights-next h f c) (flow-heights-next h f)))
      (define plan (struct-copy page-plan (plan-for d* setup high) [key setup]))
      (define p* (paged-next p h* plan))
      (define (say what) (format "run ~a, step ~a: ~a, ~s ~s" run step what (rope->string (rich-text-rope d*)) (property-set->list (rich-text-properties d*))))
      (define fresh (afresh f plan))
      (when (= 0 (random 2)) (define left (random 4)) (paged-measure! p* f (lambda () (set! left (sub1 left)) (< left 0))))
      (when (paged-known? p*) (check-equal? (facts p*) (facts fresh) (say "what was kept")))
      (unless (= 0 (random 3)) (paged-measure! p* f never) (check-equal? (facts p*) (facts fresh) (say "all")))
      (define least (apply min (for/list ([n (paged-count fresh)]) (paged-room fresh n))))
      (unless (ormap (lambda (r) (or (not (flow-line? r)) (> (flow-row-height r) least))) (rows f))
        (for* ([n (paged-count fresh)] [l (lines-of fresh f n)]) (check-true (<= -0.01 (cadr l) (caddr l) (+ 0.01 (paged-room fresh n))) (say (format "inside the room of page ~a, ~a: ~a" n (paged-room fresh n) l))))
        (check-equal? (map car (append* (for/list ([n (paged-count fresh)]) (lines-of fresh f n)))) (map flow-row-start (rows f)) (say "every line once")))
      (values d* h* p*))))

;; ---- the view ---------------------------------------------------------------------------------------

(define-values (width height) (values 520 420))
(define gap 16)
(define (rich d) (make-editor-state (rope->string (rich-text-rope d)) #:properties (rich-text-properties d) #:extensions (list (history-extension) (rich-text-extension))))
(define (show el #:width [w width] #:height [h height])
  (define hl (make-headless el #:width w #:height h #:theme light-theme))
  (root-focus! (headless-root hl) el) (headless-frame! hl) hl)
(define (rest! hl)
  (define r (headless-root hl))
  (let loop ([n 0]) (define at (root-next-deadline r)) (cond [(> n 5000) (fail "it never rests")] [at (root-tick! r at) (headless-frame! hl) (loop (add1 n))])))
(define (key! hl key . mods) (root-key! (headless-root hl) 'key-down key #:mods mods) (headless-frame! hl))
(define (click! hl x y) (for ([type '(pointer-down pointer-up)]) (root-pointer! (headless-root hl) type x y)) (headless-frame! hl))
(define (go! hl el page) (text-view-scroll-to-page! el page) (headless-frame! hl))
(define (caret el) (define-values (_a c) (text-view-selection el)) c)
(define (many word n) (for/list ([i n]) (format "~a ~a" word i)))
(define contract (apply sectioned (append (many "clause" 40) (list (cons "Annex" 'annex)) (many "item" 20) (list (cons "Closing" 'body)) (many "end" 3))))
(define (place-of el words) (caar (regexp-match-positions (regexp-quote words) (editor-state-string (text-view-document el)))))
(define (footed s)
  (define (foot n count info) (format "p~a ~a/~a of ~a" n (page-info-section-page info) (page-info-section-count info) count))
  (define (one s [sections (hash)]) (page-setup #:paper (cons (page-setup-width s) (page-setup-height s)) #:margins (page-setup-margins s) #:first-number (page-setup-first-number s) #:footer foot #:sections sections))
  (one s (for/hash ([(k v) (page-setup-sections s)]) (values k (one v)))))
(define footed-tall (footed tall))
(define (texts-of page)
  (define g (make-gfx (print-page-width page) (print-page-height page) 1))
  ((print-page-draw page) g)
  (let loop ([ops (recorded g)])
    (append-map (match-lambda [(vector 'text shaped _ ...) (list (string-append* (map styled-run-text (shaped-text-runs shaped))))]
                              [(vector (or 'translate 'clip 'transform) _ ... inner) (loop inner)]
                              [_ '()])
                ops)))

(test-case "each sheet is in the middle of the desk, with its text between its own margins, and places and presses agree there"
  (define el (text-view (rich contract) #:pages tall)) (define hl (show el)) (rest! hl)
  (define desk (- width 8))
  (define annex (place-of el "Annex"))
  (define page (text-view-page-at el annex))
  (for ([pos (list 0 annex (place-of el "Closing"))] [w '(240 400 240)])
    (go! hl el (text-view-page-at el pos))
    (define at (text-view-position-rect el pos))
    (check-= (rect-x at) (+ (floor (/ (- desk w) 2)) 20) 1)
    (when (< (rect-y at) 300)
      (click! hl (+ (rect-x at) 0.5) (+ (rect-y at) 4)) (check-equal? (caret el) pos)))
  (check-equal? (page-info->list (text-view-page-info el page)) (list page page 'annex 1 (- (text-view-page-count el) page)))
  (check-equal? (page-info-number (text-view-page-info el (text-view-page-count el))) 7)
  (check-false (text-view-page-info el 1000))
  ;; the last page's upper edge, by all that is above it
  (go! hl el 1) (define top (rect-y (text-view-position-rect el 0)))
  (define s (text-view-state-of el))
  (check-equal? (list (text-view-state-top s) (text-view-state-offset s)) '(0 0)) (check-true (< 30 top 45)))

(test-case "sheets wider than the view scroll sideways together, and the caret is shown on each"
  (define el (text-view (rich contract) #:pages tall)) (define hl (show el #:width 200)) (rest! hl)
  (for ([words '("clause 3" "item 4" "end 1")])
    (define at (place-of el words))
    (text-view-select! el at at) (key! hl 'right) (key! hl 'left)
    (define r (text-view-position-rect el at))
    (check-true (and r (<= 0 (rect-x r) 192)) (format "~a at ~a" words r))))

(test-case "a footer says the number, the section's pages and the count, and all is printed as it is shown, each page as large as its paper"
  (define el (text-view (rich contract) #:pages footed-tall)) (define hl (show el #:height 5000)) (rest! hl)
  (define count (text-view-page-count el))
  (define (flatten-nodes nodes) (append-map (lambda (n) (cons n (flatten-nodes (filter accessibility-node? (accessibility-node-children n))))) nodes))
  (define shown (for/list ([n (flatten-nodes (accessibility-nodes el))] #:when (eq? (accessibility-node-role n) 'label)) (accessibility-node-name n)))
  (define expected
    (for/list ([n (in-range 1 (add1 count))]) (define i (text-view-page-info el n)) (format "p~a ~a/~a of ~a" (page-info-number i) (page-info-section-page i) (page-info-section-count i) count)))
  (check-equal? shown expected)
  (check-equal? (last expected) (format "p7 1/1 of ~a" count))
  (define pages (paginate-text (rich contract) footed-tall))
  (check-equal? (length pages) count)
  (for ([p pages] [n (in-naturals 1)] [foot expected])
    (define setup (page-info-setup (text-view-page-info el n)))
    (check-equal? (list (print-page-width p) (print-page-height p)) (list (page-setup-width setup) (page-setup-height setup)))
    (define texts (texts-of p))
    (check-not-false (member foot texts))
    (for ([t texts] #:when (string-prefix? t "clause")) (check-equal? (text-view-page-at el (place-of el t)) n t)))
  ;; and those made a piece at a time are the same
  (define soon #f)
  (paginate-text-soon (rich contract) footed-tall (lambda (l) (set! soon l)))
  (let loop ([n 0]) (unless soon (if (> n 20000) (error "it never came") (begin (run-host-step!) (loop (add1 n))))))
  (define (seen l) (for/list ([p l]) (list (print-page-width p) (print-page-height p) (texts-of p))))
  (check-equal? (seen soon) (seen pages)))

(test-case "a letterhead that is higher than its margin stands at its distance from the edge, above the text of the first page"
  (define head (rich-text (string->rope (string-join (for/list ([i 6]) (format "address ~a" i)) "\n")) empty-property-set))
  (define setup (page-setup #:paper '(240 . 300) #:margins 40 #:header (lambda (n _count) (if (= n 1) head "short")) #:header-distance 12 #:footer (lambda (n _count) (format "~a" n)) #:footer-distance 8))
  (define d (rich (apply sectioned (many "line" 60))))
  (define el (text-view d #:pages setup)) (define hl (show el #:height 1000)) (rest! hl)
  (define (labels name) (let find ([l (accessibility-nodes el)]) (append* (for/list ([n l] #:when (accessibility-node? n)) (append (if (equal? (accessibility-node-name n) name) (list n) '()) (find (accessibility-node-children n)))))))
  (define first-line (rect-y (text-view-position-rect el 0)))
  (check-true (> first-line (+ gap 12 70)) (format "the text is below it: ~a" first-line))
  (define second-page (for/first ([i 60] #:when (= 2 (text-view-page-at el (place-of el (format "line ~a" i))))) i))
  (check-= (rect-y (text-view-position-rect el (place-of el (format "line ~a" second-page)))) (+ gap 300 gap 40) 3 "the others start at their margin")
  ;; the same pages on paper, and as many as there are without the letterhead, or one more
  (define plain (page-setup #:paper '(240 . 300) #:margins 40))
  (check-equal? (length (paginate-text d setup)) (text-view-page-count el))
  (check-true (<= (text-view-page-count el) (add1 (length (paginate-text d plain)))))
  (check-equal? (length (labels "short")) (sub1 (min 4 (text-view-page-count el)))))

(test-case "after any edits and scrolling the view draws what one made afresh does at that place"
  (random-seed 6210)
  (define setup
    (page-setup #:paper '(260 . 220) #:margins 30 #:header (lambda (n _count) (if (odd? n) (make-string 60 #\m) "head")) #:header-distance 5
                #:sections (hash 'annex (page-setup #:paper '(340 . 180) #:margins 25 #:footer (lambda (n _count) (format "~a" n)) #:footer-distance 9) 'body (page-setup #:paper '(260 . 220) #:margins 30 #:first-number 0))))
  (for ([run 14])
    (define d (doc (string-append* (for/list ([_ 12]) (some-text)))))
    (define el (text-view (rich d) #:pages setup)) (define hl (show el #:width 320))
    (for ([step 12])
      (define n (editor-state-length (text-view-document el)))
      (case (random 6)
        [(0) (root-pointer! (headless-root hl) 'wheel 100 100 #:dy (- (random 40) 15) #:dx (- (random 9) 4)) (headless-frame! hl)]
        [(1) (define at (random (add1 n))) (text-view-select! el at at) (key! hl 'enter 'meta)]
        [(2) (key! hl 'backspace)] [(3) (key! hl 'enter)]
        [(4) (define at (random (add1 n)))
             (define tr (rich-text-transaction (text-view-document el) (set-paragraph-attributes (state-rich-text (text-view-document el)) at at (hash 'section (list-ref '(annex body #f) (random 3))))))
             (when tr (text-view-dispatch! el tr) (headless-frame! hl))]
        [else (key! hl #\x)])
      (define s (text-view-state-of el))
      (define (seen v) (for/list ([l (placement-lines (placed v))]) (list (flow-row-start (placed-line-line l)) (placed-line-x l) (placed-line-top l))))
      (define again (text-view (text-view-document el) #:pages setup))
      (hash-set! (element-data again) 'view s)
      (show again #:width 320)
      (check-equal? (seen el) (seen again) (format "run ~a, step ~a, ~a" run step (list (text-view-state-top s) (text-view-state-offset s)))))))

(test-case "a section is kept with its first paragraph through Return, and undo brings back what a deletion took"
  (define el (text-view (rich (sectioned "one" '("two" . annex) "three")) #:pages tall)) (define hl (show el)) (rest! hl)
  (define (sections) (for/list ([n (in-range 1 (add1 (text-view-page-count el)))]) (page-info-section (text-view-page-info el n))))
  (check-equal? (sections) '(#f annex))
  (text-view-select! el 5 5) (key! hl 'enter) (rest! hl)
  (check-equal? (sections) '(#f annex)) (check-equal? (text-view-page-at el 4) 2)
  (text-view-select! el 3 4) (key! hl 'backspace) (rest! hl)
  (check-equal? (sections) '(#f))
  (key! hl #\z 'meta) (rest! hl)
  (check-equal? (sections) '(#f annex)))

(test-case "sections have the text's scale"
  (check-exn #rx"scale" (lambda () (page-setup #:scale 4/3 #:sections (hash 'a (page-setup))))))
