#lang racket/base
;; The gallery's page of a document in pages (rally #436): a report of a few pages, to type in, with a table that goes over a page's end, under its
;; heading row again and with lines of its own (#521, #532), a header in parts with a picture, and sheets drawn larger or smaller.
(require racket/contract/base racket/list racket/string
         "page.rkt" "../../rally/main.rkt" "../../rally/draw.rkt" "../../rally/editor.rkt" "../../rally/element.rkt"
         (only-in "../../rally/test.rkt" headless-frame! headless-key! headless-root root-overlays shortcut-mod))
(provide (contract-out [paper-pages (listof page?)]))

(define sentences
  '#("The reading room was open on every weekday." "Most visitors came in the afternoon, and stayed for an hour or two."
     "Two of the lamps were replaced." "Borrowing by post went on as before, with fewer parcels lost than the year before."
     "The catalog has all of the maps now." "A second table for large books stands at the window."))
(define (paragraph i) (string-join (for/list ([j (+ 3 (modulo (* 5 i) 6))]) (vector-ref sentences (modulo (+ (* i 2) j) 6))) " "))
(define chapters '("The year" "The rooms" "The books" "The visitors"))
(define lines
  (append* (for/list ([title chapters] [c (in-naturals)]) (cons title (for/list ([i 5]) (paragraph (+ (* 5 c) i)))))))
(define rows (cons '("Month" "Visitors" "Remarks") (for/list ([m 24]) (list (format "~a/~a" (add1 (modulo m 12)) (+ 2024 (quotient m 12))) (format "~a" (+ 200 (* 7 (modulo (* m 5) 24)))) (vector-ref sentences (modulo m 6))))))

(define (new-report)
  (define text (string-append (string-join lines "\n") "\n"))
  (define-values (headings _end)
    (for/fold ([l '()] [at 0]) ([line lines]) (values (if (member line chapters) (cons (cons at (+ at (string-length line))) l) l) (+ at (string-length line) 1))))
  (define d0 (text-document text #:extensions (list (rich-text-extension))))
  (define (written d change)   ; Undo does not take it back: this is how the report starts
    (define tr (rich-text-transaction d change #f #:annotations (list (cons add-to-history-annotation #f))))
    (if tr (apply-transaction d tr) d))
  (define d1 (written d0 (rich-text-change (changes-empty (string-length text)) (for/list ([h headings]) (property-step (car h) (cdr h) 'heading 2)))))
  (define d2 (written d1 (set-paragraph-attributes (state-rich-text d1) 0 (string-length text) (hash 'space-after 8))))
  (define-values (change _selection) (insert-table (state-rich-text d2) (car (second headings)) (table-text rows #:column-widths '(70 72 #f) #:heading-rows 1 #:lines '((3/2 "#2f6f6a") (1 "#8fb5b1")) #:margins '(4 8 4 8))))
  (written d2 change))

;; The library's name with its sign before it, for the header: one state for all pages, so that it is laid out once.
(define sign (render-picture 12 12 (lambda (g) (for ([x '(0 4 8)] [y '(3 0 2)]) (fill-rect! g "#2f6f6a" x y 3 (- 12 y))))))
(define name-with-sign
  (make-editor-state "\uFFFC The library"
                     #:extensions (list (decoration-provider 'name (lambda (_state) (decoration-set (list (replace-range 0 1 (inline-image sign #:description "")) (style-range 2 13 (text-style #:weight 'bold)))))))))

(define papers '(a5 a4 letter))
(define zooms '(1/2 1 3/2 2))
(define (setup-of paper)
  (page-setup #:paper paper #:margins (if (eq? paper 'a5) 54 72)
              #:header (lambda (page _count) (and (> page 1) (page-line #:left name-with-sign #:right "Report of the year")))
              #:footer (lambda (page count) (format "~a of ~a" page count))))

(define (pages-view)
  (define document (signal (new-report) #:equal? eq?))
  (define in-pages? (signal #t))
  (define paper (signal 0))
  (define zoom (signal 1))
  (define count (signal #f))
  (define setup? (signal #f))
  (define margin (signal 54))
  ;; the pages for the printer, made while the window goes on: #f, how much is done, or how many there are
  (define printed (signal #f))
  (define stop! void)
  (define (prepare!)
    (stop!)
    (signal-set! printed 0.0)
    (set! stop! (paginate-text-soon (signal-peek document) (setup-of (list-ref papers (signal-peek paper))) #:paragraph-space 'larger
                                    #:on-progress (lambda (done) (signal-set! printed (exact->inexact done)))
                                    (lambda (pages) (signal-set! printed (length pages))))))
  (define view
    (text-view document #:key 'view #:name "Report" #:grow 1 #:styled? #t #:on-change (lambda (d _tr) (signal-set! document d))
               #:pages (signal-map (lambda (on? p) (and on? (setup-of (list-ref papers p)))) in-pages? paper)
               #:paragraph-space 'larger #:zoom (signal-map (lambda (i) (list-ref zooms i)) zoom)
               #:on-pages (lambda (n) (signal-set! count n))))
  ;; the text behind the caret goes on at the top of the next page, in the same paragraph
  (define (break-here!)
    (define-values (from to) (text-view-selection view))
    (define d (text-view-document view))
    (define tr (rich-text-transaction d (rich-text-change (changes (editor-state-length d) (list (list from to "\f"))) (list (property-step from (add1 from) 'page-break #t)))
                                      (selection-cursor (add1 from))))
    (when tr (text-view-dispatch! view tr)))
  ;; from the page that the first row in view is on
  (define (go! way)
    (define page (text-view-page-at view (text-view-state-top (text-view-state-of view))))
    (when page (text-view-scroll-to-page! view (max 1 (+ page way)))))
  (column #:gap 8 #:grow 1
          (wrap-row #:gap 8 #:align 'center
               (checkbox "Pages" #:key 'pages #:checked? in-pages? #:on-change (lambda (on?) (signal-set! in-pages? on?)))
               (choice '("A5" "A4" "Letter") #:key 'paper #:name "Paper" #:selection paper #:on-change (lambda (p) (signal-set! paper p)))
               (choice '("50%" "100%" "150%" "200%") #:key 'zoom #:name "Zoom" #:selection zoom #:on-change (lambda (z) (signal-set! zoom z)))
               (button "Page break" #:key 'break #:enabled? in-pages? #:action (lambda () (text-view-run! view 'page-break)))
               (button "Break here" #:key 'break-here #:enabled? in-pages? #:action break-here!)
               (button "Previous page" #:key 'previous #:enabled? in-pages? #:action (lambda () (go! -1)))
               (button "Next page" #:key 'next #:enabled? in-pages? #:action (lambda () (go! 1)))
               (button "Prepare to print" #:key 'prepare #:action prepare!)
               (text (signal-map (lambda (p) (cond [(not p) ""] [(exact? p) (format "~a pages to print" p)] [else (format "Preparing ~a%" (inexact->exact (round (* 100 p))))])) printed)
                     #:key 'printed #:style-class 'secondary)
               (button "Page Setup" #:key 'setup #:action (lambda () (signal-set! setup? #t)))
               (text (signal-map (lambda (on? n) (if (and on? n) (format "~a pages" n) "")) in-pages? count) #:key 'count #:style-class 'secondary))
          view
          (page-setup-dialog #:open? setup? #:on-dismiss (lambda () (signal-set! setup? #f))
                             #:paper 'a5 #:margins 54
                             #:on-choose (lambda (chosen m)
                                           (define i (index-of papers chosen))
                                           (when i (signal-set! paper i))
                                           (signal-set! margin m)
                                           (signal-set! in-pages? #t)))))

(define (go-to! hl el words)
  (define v (part el 'view))
  (define at (caar (regexp-match-positions (regexp-quote words) (editor-state-string (text-view-document v)))))
  (focus-on! hl v) (text-view-select! v at at) (headless-frame! hl)
  at)
(define pages-page
  (page 'pages "Pages" #:icon 'document
        #:about "A report on sheets of paper, edited there. Command-Return or Control-Enter starts a new page at the caret, and at the start of a page takes that out again. Break here goes on with the same paragraph on the next page. The table's heading stands again on each page it goes on to. Zoom draws the sheets larger or smaller, with the same lines on them. Page Setup chooses the paper and the margins. A page break in a tree starts a new page when that tree is paginated."
        #:view pages-view
        #:checks
        (list
         (check "a chapter starts a page, and Undo takes that back"
                (lambda (hl el)
                  (define v (part el 'view))
                  (define at (go-to! hl el "The books"))
                  (headless-key! hl 'enter #:mods (list (shortcut-mod)))
                  (expect "a page of its own" (= (text-view-page-at v at) (add1 (text-view-page-at v (sub1 at)))) #t)
                  (headless-key! hl #\z #:mods (list (shortcut-mod)))
                  (expect "the text" (editor-state-string (text-view-document v)) (editor-state-string (new-report)))))
         (check "what is typed is on its page, and the pages go on from there"
                (lambda (hl el)
                  (define v (part el 'view))
                  (define at (go-to! hl el "The visitors"))
                  (define page (text-view-page-at v at))
                  (type! hl "All of ")
                  (expect "the page" (text-view-page-at v (+ at 3)) page)))
         (check "a page breaks inside a paragraph, which stays one, and Undo takes that back"
                (lambda (hl el)
                  (define v (part el 'view))
                  (define at (+ 40 (go-to! hl el "The books")))
                  (text-view-select! v at at) (headless-frame! hl)
                  (define page (text-view-page-at v at))
                  (click! hl (part el 'break-here)) (headless-frame! hl)
                  (expect "goes on there" (text-view-page-at v (+ at 2)) (add1 page))
                  (expect "the text" (string-length (editor-state-string (text-view-document v))) (add1 (string-length (editor-state-string (new-report)))))
                  (focus-on! hl v)
                  (headless-key! hl #\z #:mods (list (shortcut-mod)))
                  (expect "back" (text-view-page-at v (+ at 2)) page)))
         (check "zoom moves no line to another page"
                (lambda (hl el)
                  (define v (part el 'view))
                  (define at (go-to! hl el "The visitors"))
                  (define (seen) (list (text-view-page-at v at) (text-view-page-count v)))
                  (define before (seen))
                  (for ([z '(1/2 2)]) (set-property! v 'zoom z) (headless-frame! hl) (expect "the pages" (seen) before))))
         (check "other paper, and none"
                (lambda (hl el)
                  (define v (part el 'view))
                  (define end (editor-state-length (text-view-document v)))
                  (define a5 (text-view-page-at v end))
                  (set-property! v 'pages (setup-of 'a4)) (headless-frame! hl)
                  (expect "fewer of A4" (< (text-view-page-at v end) a5) #t)
                  (click! hl (part el 'pages))
                  (expect "none" (text-view-page-at v end) #f)))
         (check "it is printed on the pages it is shown on"
                (lambda (hl el)
                  (define v (part el 'view))
                  (define d (text-view-document v))
                  (expect "pages" (length (paginate-text d (setup-of 'a5))) (text-view-page-at v (editor-state-length d)))))
         (check "Page Setup opens, and a tree with a page break is two pages"
                (lambda (hl el)
                  (click! hl (part el 'setup)) (headless-frame! hl)
                  (define box (findf dialog? (cons el (element-descendants el))))
                  (expect "open" (and box (dialog-shown? box)) #t)
                  (define ok (for*/first ([o (in-list (root-overlays (headless-root hl)))]
                                          [e (in-list (cons o (element-descendants o)))]
                                          #:when (and (button? e) (equal? (button-text e) "OK")))
                               e))
                  (click! hl ok)
                  (headless-frame! hl)
                  (expect "two pages" (length (paginate (column (text "Above the break") (page-break) (text "Below the break"))
                                                       #:paper 'a5 #:margins 40))
                          2))))))

(define paper-pages (list pages-page))
