#lang racket/base
;; The gallery's page of a document in pages (rally #436): a report of a few pages, to type in, with a table that goes over a page's end.
(require racket/contract/base racket/list racket/string
         "page.rkt" "../../rally/main.rkt" "../../rally/editor.rkt" "../../rally/element.rkt"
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
  (define-values (change _selection) (insert-table (state-rich-text d2) (car (second headings)) (table-text rows #:column-widths '(70 60 #f))))
  (written d2 change))

(define papers '(a5 a4 letter))
(define (setup-of paper)
  (page-setup #:paper paper #:margins (if (eq? paper 'a5) 54 72)
              #:header (lambda (page count) (and (> page 1) "Report of the library"))
              #:footer (lambda (page count) (format "~a of ~a" page count))))

(define (pages-view)
  (define document (signal (new-report) #:equal? eq?))
  (define in-pages? (signal #t))
  (define paper (signal 0))
  (define count (signal #f))
  (define setup? (signal #f))
  (define margin (signal 54))
  (define view
    (text-view document #:key 'view #:name "Report" #:grow 1 #:styled? #t #:on-change (lambda (d _tr) (signal-set! document d))
               #:pages (signal-map (lambda (on? p) (and on? (setup-of (list-ref papers p)))) in-pages? paper)
               #:on-pages (lambda (n) (signal-set! count n))))
  ;; from the page that the first row in view is on
  (define (go! way)
    (define page (text-view-page-at view (text-view-state-top (text-view-state-of view))))
    (when page (text-view-scroll-to-page! view (max 1 (+ page way)))))
  (column #:gap 8 #:grow 1
          (wrap-row #:gap 8 #:align 'center
               (checkbox "Pages" #:key 'pages #:checked? in-pages? #:on-change (lambda (on?) (signal-set! in-pages? on?)))
               (choice '("A5" "A4" "Letter") #:key 'paper #:name "Paper" #:selection paper #:on-change (lambda (p) (signal-set! paper p)))
               (button "Page break" #:key 'break #:enabled? in-pages? #:action (lambda () (text-view-run! view 'page-break)))
               (button "Previous page" #:key 'previous #:enabled? in-pages? #:action (lambda () (go! -1)))
               (button "Next page" #:key 'next #:enabled? in-pages? #:action (lambda () (go! 1)))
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
        #:about "A report on sheets of paper, edited there. Command-Return or Control-Enter starts a new page at the caret, and at the start of a page takes that out again. Page Setup chooses the paper and the margins. A page break in a tree starts a new page when that tree is paginated."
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
