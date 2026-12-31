#lang racket/base
;; The gallery's page of a document in pages (rally #436): a report of a few pages, to type in, with a table that goes over a page's end, under its
;; heading row again and with lines of its own (#521, #532), a header in parts with a picture, and sheets drawn larger or smaller, one below another or side by side. And one of a report whose parts
;; have pages of their own: a letterhead that only the first page makes room for (#629), an annex on its side, and numbers that start again (#621). And one with notes at
;; the foot of its pages and a header, which are edited there (#520, #622). And one with pictures and a button beside, over and under its text (#537).
(require racket/contract/base racket/list racket/string
         "page.rkt" "../../rally/main.rkt" "../../rally/print.rkt" "../../rally/draw.rkt" "../../rally/editor.rkt" "../../rally/element.rkt"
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

(define papers '((a5 . "A5") (a4 . "A4") (letter . "Letter")))
(define zooms '(1/2 1 3/2 2))
(define across '((1 . "One page across") (2 . "Two pages") (fit . "As many as fit")))
(define ((name-in names) v) (cdr (assv v names)))
(define (setup-of paper)
  (page-setup #:paper paper #:margins (if (eq? paper 'a5) 54 72)
              #:header (lambda (page _count) (and (> page 1) (page-line #:left name-with-sign #:right "Report of the year")))
              #:footer (lambda (page count) (format "~a of ~a" page count))))

(define (pages-view)
  (define document (signal (new-report) #:equal? eq?))
  (define in-pages? (signal #t))
  (define paper (signal 'a5))
  (define zoom (signal 1))
  (define beside (signal 1))
  (define count (signal #f))
  (define setup? (signal #f))
  (define margin (signal 54))
  ;; the pages for the printer, or a PDF of them, made while the window goes on: how far that is
  (define printed (signal ""))
  (define stop! void)
  (define ((so-far doing) done) (signal-set! printed (format "~a ~a%" doing (inexact->exact (round (* 100 done))))))
  (define (prepare! on-pages)
    (stop!)
    (set! stop! (paginate-text-soon (signal-peek document) (setup-of (signal-peek paper)) #:paragraph-space 'larger
                                    #:on-progress (so-far "Preparing") on-pages)))
  (define (count-pages! pages) (signal-set! printed (format "~a pages to print" (length pages))))
  ;; a page is drawn and written at a time; a program would give it the port of a file
  (define (write-pdf! pages)
    (define out (open-output-bytes))
    (set! stop! (pages->pdf-soon pages out #:title "Report" #:author "The library" #:language "en" #:on-progress (so-far "Writing")
                                 #:on-problem (lambda (_problem) (signal-set! printed "The PDF could not be made"))
                                 (lambda () (signal-set! printed (format "A PDF of ~a pages, ~a KB" (length pages) (quotient (file-position out) 1024)))))))
  (define view
    (text-view document #:key 'view #:name "Report" #:grow 1 #:styled? #t #:on-change (lambda (d _tr) (signal-set! document d))
               #:pages (signal-map (lambda (on? p) (and on? (setup-of p))) in-pages? paper)
               #:paragraph-space 'larger #:zoom zoom
               #:pages-across beside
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
               (choice (map car papers) #:label (name-in papers) #:key 'paper #:name "Paper" #:selected paper #:on-change (lambda (p) (signal-set! paper p)))
               (choice zooms #:label (lambda (z) (format "~a%" (* 100 z))) #:key 'zoom #:name "Zoom" #:selected zoom #:on-change (lambda (z) (signal-set! zoom z)))
               (choice (map car across) #:label (name-in across) #:key 'across #:name "Pages side by side" #:selected beside #:on-change (lambda (i) (signal-set! beside i)))
               (button "Page break" #:key 'break #:enabled? in-pages? #:action (lambda () (text-view-run! view 'page-break)))
               (button "Break here" #:key 'break-here #:enabled? in-pages? #:action break-here!)
               (button "Previous page" #:key 'previous #:enabled? in-pages? #:action (lambda () (go! -1)))
               (button "Next page" #:key 'next #:enabled? in-pages? #:action (lambda () (go! 1)))
               (button "Prepare to print" #:key 'prepare #:action (lambda () (prepare! count-pages!)))
               (button "Make a PDF" #:key 'make-pdf #:action (lambda () (prepare! write-pdf!)))
               (text printed #:key 'printed #:style-class 'secondary)
               (button "Page Setup" #:key 'setup #:action (lambda () (signal-set! setup? #t)))
               (text (signal-map (lambda (on? n) (if (and on? n) (format "~a pages" n) "")) in-pages? count) #:key 'count #:style-class 'secondary))
          view
          (page-setup-dialog #:open? setup? #:on-dismiss (lambda () (signal-set! setup? #f))
                             #:paper 'a5 #:margins 54
                             #:on-choose (lambda (chosen m)
                                           (when (assq chosen papers) (signal-set! paper chosen))
                                           (signal-set! margin m)
                                           (signal-set! in-pages? #t)))))

(define (go-to! hl el words)
  (define v (part el 'view))
  (define at (caar (regexp-match-positions (regexp-quote words) (editor-state-string (text-view-document v)))))
  (focus-on! hl v) (text-view-select! v at at) (headless-frame! hl)
  at)
(define pages-page
  (page 'pages "Pages" #:icon 'document
        #:about "A report on sheets of paper, edited there. Command-Return or Control-Enter starts a new page at the caret, and at the start of a page takes that out again. Break here goes on with the same paragraph on the next page. The table's heading stands again on each page it goes on to. Zoom draws the sheets larger or smaller, with the same lines on them, and they stand one below another, two side by side or as many as the window has room for. Page Setup chooses the paper and the margins. Make a PDF writes the pages one at a time, while the window goes on, with the chapters as its bookmarks and the table as one for a screen reader. A page break in a tree starts a new page when that tree is paginated."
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
         (check "two pages side by side, and as many as fit"
                (lambda (hl el)
                  (define v (part el 'view))
                  (define at (go-to! hl el "The rooms"))
                  (define count (text-view-page-count v))
                  (define page (text-view-page-at v at))
                  (define next (for/first ([pos (in-naturals)] #:when (= 2 (text-view-page-at v pos))) pos))
                  (set-property! v 'zoom 1/2)
                  (for ([n '(2 fit)])
                    (set-property! v 'pages-across n) (text-view-scroll-to-page! v 1) (headless-frame! hl)
                    (define-values (one two) (values (text-view-position-rect v 0) (text-view-position-rect v next)))
                    (expect "beside the first" (and one two (> (rect-x two) (rect-right one))) #t)
                    (expect "on the same pages" (list (text-view-page-at v at) (text-view-page-count v)) (list page count)))))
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
         (check "a PDF of it has its chapters as bookmarks and its table as one"
                (lambda (_hl el)
                  (define file (pages->pdf (paginate-text (text-view-document (part el 'view)) (setup-of 'a5)) #:title "Report" #:language "en"))
                  (for ([c chapters]) (expect c (regexp-match? (byte-regexp (bytes-append #"/Title [(]" (string->bytes/utf-8 c))) file) #t))
                  (expect "tables" (length (regexp-match* #rx#"/S /Table" file)) 1)))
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
                  (expect "two pages" (length (paginate (column (text "Above the break") (text "Below the break" #:page-break-before? #t))
                                                       #:paper 'a5 #:margins 40))
                          2))))))


;; ---- parts with pages of their own ------------------------------------------------------------------

(define letter-lines (append (list "Dear members," "Here is the report of the year, with the figures in an annex.") (for/list ([i 12]) (paragraph i)) (list "The figures" "All months of two years, on paper that lies on its side." "A closing word") (for/list ([i 6]) (paragraph (+ 3 i)))))
(define (line-start title) (let loop ([l letter-lines] [at 0]) (if (equal? (car l) title) at (loop (cdr l) (+ at 1 (string-length (car l)))))))
(define (new-letter)
  (define text (string-append (string-join letter-lines "\n") "\n"))
  (define n (string-length text))
  (define d0 (text-document text #:extensions (list (rich-text-extension))))
  (define (written d change) (define tr (rich-text-transaction d change #f #:annotations (list (cons add-to-history-annotation #f)))) (if tr (apply-transaction d tr) d))
  (define (at title) (values (line-start title) (+ (line-start title) (string-length title))))
  (define-values (a a-end) (at "The figures")) (define-values (b b-end) (at "A closing word"))
  (define d1 (written d0 (rich-text-change (changes-empty n) (list (property-step a a-end 'heading 2) (property-step b b-end 'heading 2)
                                                                   (property-step a-end (add1 a-end) 'section 'annex) (property-step b-end (add1 b-end) 'section 'closing)))))
  (define d2 (written d1 (set-paragraph-attributes (state-rich-text d1) 0 n (hash 'space-after 8))))
  (define-values (change _selection) (insert-table (state-rich-text d2) b (table-text (map (lambda (r) (append r '("Open as planned"))) (take rows 13)) #:column-widths '(70 72 #f #f) #:heading-rows 1)))
  (written d2 change))
(define letterhead
  (let* ([s "The library\n12 Harbour Street\nOpen from nine to five\n"] [n (string-length s)])
    (make-editor-state s #:extensions (list (decoration-provider 'letterhead (lambda (_state) (decoration-set (list (style-range 0 11 (text-style #:weight 'bold #:size 3/2)) (style-range 12 n 'dim)))))))))
(define (letter-setup sideways? high?)
  (define (foot n count info) (page-line #:left (case (page-info-section info) [(annex) "Annex"] [(closing) "Closing"] [else "Report"])
                                         #:right (format "~a (~a of ~a here, ~a in all)" n (page-info-section-page info) (page-info-section-count info) count)))
  (page-setup #:paper 'a5 #:margins 54 #:header (lambda (n _count info) (cond [(and high? (= 1 (page-info-sheet info))) letterhead] [(= 1 (page-info-sheet info)) #f] [else "Report of the year"]))
              #:header-distance 24 #:footer foot
              #:sections (hash 'annex (page-setup #:paper (if sideways? '(595 . 420) 'a5) #:margins 40 #:header (lambda (_n _count) "Annex: the figures") #:footer foot #:first-number 1)
                               'closing (page-setup #:paper 'a5 #:margins 54 #:footer foot #:first-number 1))))
(define (sections-view)
  (define document (signal (new-letter) #:equal? eq?))
  (define sideways? (signal #t))
  (define high? (signal #t))
  (define view
    (text-view document #:key 'view #:name "Report with an annex" #:grow 1 #:styled? #t #:on-change (lambda (d _tr) (signal-set! document d))
               #:pages (signal-map letter-setup sideways? high?) #:paragraph-space 'larger))
  (define (go! title) (text-view-scroll-to-page! view (or (text-view-page-at view (caar (regexp-match-positions (regexp-quote title) (editor-state-string (text-view-document view))))) 1)))
  ;; the paragraph at the caret starts the annex, or no longer does
  (define (toggle!)
    (define-values (_from at) (text-view-selection view))
    (define d (text-view-document view))
    (define has? (hash-ref (text-paragraph-attributes (car (text-paragraphs (state-rich-text d) at at))) 'section #f))
    (define tr (rich-text-transaction d (set-paragraph-attributes (state-rich-text d) at at (hash 'section (and (not has?) 'annex)))))
    (when tr (text-view-dispatch! view tr)))
  (column #:gap 8 #:grow 1
          (wrap-row #:gap 8 #:align 'center
               (checkbox "Annex on its side" #:key 'sideways #:checked? sideways? #:on-change (lambda (on?) (signal-set! sideways? on?)))
               (checkbox "Letterhead" #:key 'high #:checked? high? #:on-change (lambda (on?) (signal-set! high? on?)))
               (button "Start annex here" #:key 'here #:action toggle!)
               (button "First page" #:key 'first #:action (lambda () (text-view-scroll-to-page! view 1)))
               (button "Annex" #:key 'annex #:action (lambda () (go! "The figures")))
               (button "Closing" #:key 'closing #:action (lambda () (go! "A closing word"))))
          view))
(define sections-page
  (page 'sections "Pages that differ" #:icon 'document
        #:about "A report in three parts. The letterhead is higher than the margin, and moves the text of the first page and of no other. The annex lies on its side, with a header and page numbers of its own, and the closing word starts at 1 again. Start annex here makes the paragraph at the caret begin such a part, or takes that back."
        #:view sections-view
        #:checks
        (list
         (check "the annex starts a page on wide paper, and the closing one that stands"
                (lambda (hl el)
                  (define v (part el 'view))
                  (define (info title) (text-view-page-info v (text-view-page-at v (go-to! hl el title))))
                  (define (wide? i) (> (page-setup-width (page-info-setup i)) (page-setup-height (page-info-setup i))))
                  (define-values (annex closing) (values (info "The figures") (info "A closing word")))
                  (expect "the annex" (list (page-info-section annex) (page-info-number annex) (wide? annex)) '(annex 1 #t))
                  (expect "the closing" (list (page-info-section closing) (page-info-number closing) (wide? closing)) '(closing 1 #f))
                  (click! hl (part el 'sideways)) (headless-frame! hl)
                  (expect "stands" (wide? (info "The figures")) #f)))
         (check "the letterhead moves the text of the first page alone"
                (lambda (hl el)
                  (define v (part el 'view))
                  (define (top page) (text-view-scroll-to-page! v page) (headless-frame! hl) 
                    ;; the first letter in view, for a page may go on with a paragraph of the page before
                    (rect-y (for/or ([at (in-range (text-view-state-top (text-view-state-of v)) (string-length (editor-state-string (text-view-document v))))]) (text-view-position-rect v at))))
                  (define-values (first-with second-with) (values (top 1) (top 2)))
                  (click! hl (part el 'high)) (headless-frame! hl)
                  (expect "the first" (> first-with (+ 20 (top 1))) #t)
                  (expect "the second" (< (abs (- second-with (top 2))) 2) #t)))
         (check "a paragraph starts the annex, and Undo takes that back"
                (lambda (hl el)
                  (define v (part el 'view))
                  (define (seen) (map (lambda (n) (let ([i (text-view-page-info v n)]) (and i (page-info-section i)))) '(1 2 3 4)))
                  (define before (seen))
                  (go-to! hl el "Dear members,") (click! hl (part el 'here)) (headless-frame! hl)
                  (expect "all of it" (car (seen)) 'annex)
                  (focus-on! hl v) (headless-key! hl #\z #:mods (list (shortcut-mod)))
                  (expect "back" (seen) before))))))

;; ---- notes at the foot, and a header that is edited -----------------------------------------------------

;; What a note is belongs to the program: here a character in the text with an id, a number that goes by the order of those characters, and a document for each id. Rally keeps room
;; for it at the foot of the page that has the character (#520), and edits it there (#622).
(define mark #\uFFFC)
(define note-line (render-picture 120 7 (lambda (g) (fill-rect! g "#8a8a8a" 0 3 120 1))))
(define line-above (make-editor-state (string mark) #:extensions (list (decoration-provider 'line (lambda (_state) (decoration-set (list (replace-range 0 1 (inline-image note-line #:description "")))))))))
(define (new-text s) (text-document (string-append s "\n") #:extensions (list (rich-text-extension))))
(define first-notes (list "Counted at the door, so those who came twice are counted twice." "The lamps are from the old hall. They were rewired in spring, and the two that could not be were replaced by new ones of the same make."
                          "By post, not by courier."))
(define (new-minutes)
  (define text (string-append (string-join (for/list ([i 14]) (paragraph i)) "\n") "\n"))
  (define places (for/list ([words '("on every weekday" "the lamps were replaced" "Borrowing by post")]) (cdar (regexp-match-positions words text))))
  (define with-marks (let loop ([places (reverse places)] [t text]) (if (null? places) t (loop (cdr places) (string-append (substring t 0 (car places)) (string mark) (substring t (car places)))))))
  (define marks (map car (regexp-match-positions* (string mark) with-marks)))
  (define d (text-document with-marks #:extensions (list (rich-text-extension))))
  (define n (string-length with-marks))
  (define change (rich-text-change (changes-empty n) (for/list ([at marks] [id (in-naturals)]) (property-step at (add1 at) 'foot id))))
  (define d1 (apply-transaction d (rich-text-transaction d change #f #:annotations (list (cons add-to-history-annotation #f)))))
  (apply-transaction d1 (rich-text-transaction d1 (set-paragraph-attributes (state-rich-text d1) 0 n (hash 'space-after 8)) #f #:annotations (list (cons add-to-history-annotation #f)))))
;; The notes of a document in their order: (cons place id)
(define (note-places d)
  (sort (for/list ([r (property-set->list (rich-text-properties (state-rich-text d)))] #:when (eq? (third r) 'foot)) (cons (first r) (fourth r))) < #:key car))
;; 12 as ¹²
(define (raised n) (list->string (for/list ([c (number->string n)]) (string-ref "⁰¹²³⁴⁵⁶⁷⁸⁹" (- (char->integer c) 48)))))
;; the same decorations for the same number, so that a note is laid out again only when it has another
(define number-before (let ([made (make-hash)]) (lambda (n) (hash-ref! made n (lambda () (decoration-set (list (line-decoration 0 #:prefix (string-append (raised n) " ")))))))))

(define (notes-view)
  (define document (signal (new-minutes) #:equal? eq?))
  (define notes (signal (for/hash ([s first-notes] [id (in-naturals)]) (values id (new-text s))) #:equal? eq?))
  (define header (signal (new-text "Minutes of the reading room") #:equal? eq?))
  (define places (signal-map note-places document))
  ;; while the order of the notes is the same, so is the setup, and typing asks nothing about them
  (define order (signal-map (lambda (l) (map cdr l)) places))
  (define (setup notes header order)
    (define numbers (for/hash ([id order] [n (in-naturals 1)]) (values id n)))
    (page-setup #:paper 'a5 #:margins 54
                #:header (lambda (_page _count) (margin-text header #:name "Header" #:on-change (lambda (d _tr) (signal-set! header-signal d))))
                #:footer (lambda (page count) (format "~a of ~a" page count))
                #:foot (lambda (id)
                         (define d (hash-ref notes id #f))
                         (and d (margin-text d #:name (format "Note ~a" (hash-ref numbers id "")) #:decorations (number-before (hash-ref numbers id 0))
                                             #:on-change (lambda (d _tr) (signal-set! notes-signal (hash-set (signal-peek notes-signal) id d))))))
                #:foot-separator (lambda (_goes-on?) line-above)))
  (define-values (header-signal notes-signal) (values header notes))
  (define view
    (text-view document #:key 'view #:name "Minutes" #:grow 1 #:styled? #t #:on-change (lambda (d _tr) (signal-set! document d)) #:paragraph-space 'larger
               #:pages (signal-map setup notes header order)
               #:decorations (signal-map (lambda (l) (decoration-set (for/list ([place l] [n (in-naturals 1)]) (replace-range (car place) (add1 (car place)) (raised n))))) places)))
  (define (add-note!)
    (define-values (_from at) (text-view-selection view))
    (define id (add1 (apply max 0 (hash-keys (signal-peek notes)))))
    (define d (text-view-document view))
    (signal-set! notes (hash-set (signal-peek notes) id (new-text "")))
    (define tr (rich-text-transaction d (rich-text-change (changes (editor-state-length d) (list (list at at (string mark)))) (list (property-step at (add1 at) 'foot id))) (selection-cursor (add1 at))))
    (when tr (text-view-dispatch! view tr) (text-view-edit-margin! view 'foot id)))
  (column #:gap 8 #:grow 1
          (wrap-row #:gap 8 #:align 'center
               (button "Add a note" #:key 'add #:action add-note!)
               (button "Edit the header" #:key 'header #:action (lambda () (text-view-edit-margin! view 'header (or (text-view-page-at view (text-view-state-top (text-view-state-of view))) 1))))
               (button "Done" #:key 'done #:action (lambda () (text-view-close-margin! view))))
          view))
(define (typed hl v s) (for ([c s]) (headless-key! hl c)) (headless-frame! hl) v)
(define notes-page
  (page 'page-notes "Notes on pages" #:icon 'document
        #:about "Notes at the foot of the page that has their number, which goes with the line when it moves to another page. A click on a note edits it there, and a double click on the header edits that, on all pages at once. Escape goes back to the text. A note that does not fit goes on at the foot of the next page."
        #:view notes-view
        #:checks
        (list
         (check "a new note is typed at the foot, and has its number by its place"
                (lambda (hl el)
                  (define v (part el 'view))
                  (define at (go-to! hl el "Two of the lamps"))
                  (click! hl (part el 'add)) (headless-frame! hl)
                  (define note (text-view-margin-view v))
                  (expect "it is open" (and note #t) #t)
                  (typed hl v "By hand.")
                  (expect "the note" (editor-state-string (text-view-document note)) "By hand.\n")
                  (expect "the text" (string-length (editor-state-string (text-view-document v))) (add1 (string-length (editor-state-string (new-minutes)))))
                  (headless-key! hl 'escape) (headless-frame! hl)
                  (expect "closed" (text-view-margin-view v) #f)))
         (check "the header is edited in its place, on every page"
                (lambda (hl el)
                  (define v (part el 'view))
                  (click! hl (part el 'header)) (headless-frame! hl)
                  (typed hl v ", May")
                  (click! hl (part el 'done)) (headless-frame! hl)
                  (for ([page '(1 2)])
                    (define said ((page-setup-header (property v 'pages)) page 2))
                    (expect "the header" (editor-state-string (margin-text-document said)) "Minutes of the reading room, May\n")))))))

;; ---- pictures and boxes beside the text (rally #537) ------------------------------------------------------

;; Each stands for a character in the text with a name; what the name stands for is the program's to say, and so is how it changes.
(define harbour
  (render-picture 300 200 #:scale 2
    (lambda (g)
      (fill-rect! g "#cfe3ea" 0 0 300 200) (fill-rounded-rect! g "#f4d58d" 215 25 44 44 22)
      (fill-rect! g "#4f8a93" 0 130 300 70)
      (for ([x '(30 62 94 140)] [high '(70 95 60 82)] [ink '("#8d5b4c" "#b5735c" "#73493d" "#a2674f")]) (fill-rect! g ink x (- 134 high) 30 high) (fill-rect! g "#f3e9dc" (+ x 9) (- 148 high) 12 12))
      (for ([y '(146 160 176)] [x '(20 120 200)]) (fill-rect! g "#7fb0b7" x y 70 2)))))
(define draft-mark (render-picture 280 90 #:scale 2 (lambda (g) (draw-text! g 280 90 "DRAFT" (hash 'font (font #:size 76 #:weight 'bold) 'foreground (color-with-alpha "#b86a6a" 0.25)) #:align 'center))))
(define story-lines (append '("The harbour library") (for/list ([i 9]) (paragraph (+ i 2)))))
(define (new-story)
  ;; the names by the paragraph that has them, at its start
  (define names (hash 0 '(sign draft) 1 '(harbour) 3 '(hours) 6 '(wide)))
  (define text (string-append* (for/list ([l story-lines] [i (in-naturals)]) (string-append (make-string (length (hash-ref names i '())) mark) l "\n"))))
  (define places (map car (regexp-match-positions* (string mark) text)))
  (define d (text-document text #:extensions (list (rich-text-extension))))
  (define n (string-length text))
  (define (written d change) (apply-transaction d (rich-text-transaction d change #f #:annotations (list (cons add-to-history-annotation #f)))))
  (define d1 (written d (rich-text-change (changes-empty n) (cons (property-step 0 (caar (regexp-match-positions "\n" text)) 'heading 2) (for/list ([at places] [name (append* (map cdr (sort (hash->list names) < #:key car)))]) (property-step at (add1 at) 'floating name))))))
  (written d1 (set-paragraph-attributes (state-rich-text d1) 0 n (hash 'space-after 8))))
(define standings '((beside . "Beside the text") (between . "Between the lines") (over . "Over the text") (under . "Under the text")))
(define sides '((left . "At the left") (right . "At the right")))
(define (story-view)
  (define document (signal (new-story) #:equal? eq?))
  (define stands (signal 'beside))
  (define side (signal 'right))
  (define in-pages? (signal #t))
  (define opened (signal 0))
  (define hours
    (inline-view (inputs button-type #:key 'hours (inputs text-type "Opening hours") #:action (lambda () (signal-update! opened add1)))))
  ;; the sign and the mark have their places on paper, so without pages they are not there
  (define (stands-there stands side in-pages?)
    (define harbour-now (floating (inline-image harbour #:width 150 #:height 100 #:description "The harbour") #:stands stands #:x side #:y 3 #:apart 10))
    (define others
      (hash 'sign (floating (inline-image sign #:width 24 #:height 24 #:description "The library's sign") #:stands 'over #:x-from 'page #:x 20 #:y-from 'page #:y 20)
            'draft (floating (inline-image draft-mark #:description "Draft") #:stands 'under #:x 'center #:y 'center #:y-from 'page)
            'hours (floating hours #:x 'left #:y 3)
            'wide (floating (inline-image harbour #:width 210 #:height 60 #:description "The harbour, wide") #:stands 'between #:x 'center #:y 0)))
    (lambda (name) (cond [(eq? name 'harbour) harbour-now] [(and (not in-pages?) (memq name '(sign draft))) #f] [else (hash-ref others name #f)])))
  (define view
    (text-view document #:key 'view #:name "Story" #:grow 1 #:styled? #t #:on-change (lambda (d _tr) (signal-set! document d)) #:paragraph-space 'larger
               #:pages (signal-map (lambda (on?) (and on? (page-setup #:paper 'a5 #:margins 54))) in-pages?)
               #:floating (signal-map stands-there stands side in-pages?)))
  (column #:gap 8 #:grow 1
          (wrap-row #:gap 8 #:align 'center
               (choice (map car standings) #:label (name-in standings) #:key 'stands #:name "The harbour stands" #:selected stands #:on-change (lambda (i) (signal-set! stands i)))
               (choice (map car sides) #:label (name-in sides) #:key 'side #:name "Side" #:selected side #:on-change (lambda (i) (signal-set! side i)))
               (checkbox "Pages" #:key 'pages #:checked? in-pages? #:on-change (lambda (on?) (signal-set! in-pages? on?)))
               (text (signal-map (lambda (n) (if (= n 0) "" (format "Opening hours pressed ~a times" n))) opened) #:key 'opened #:style-class 'secondary))
          view))
(define story-page
  (page 'page-pictures "Pictures beside text" #:icon 'document
        #:about "Pictures and a button that stand at places of their own. The text goes round the harbour, or stops above it, or runs under or over it. A click on a picture selects it, and Delete takes it away. The mark behind the text and the sign in the corner keep their places on the sheet."
        #:view story-view
        #:checks
        (list
         (check "the text goes round the harbour, and is as wide as ever where that is over it"
                (lambda (hl el)
                  (define v (part el 'view))
                  (define from (+ 1 (caar (regexp-match-positions (regexp-quote (list-ref story-lines 1)) (editor-state-string (text-view-document v))))))
                  (define (right) (for/fold ([x 0]) ([at (in-range from (+ from 120))]) (define r (text-view-position-rect v at)) (if r (max x (rect-x r)) x)))
                  (define beside (right))
                  (set-property! v 'floating (let ([says (property v 'floating)]) (lambda (name) (and (not (eq? name 'harbour)) (says name))))) (headless-frame! hl)
                  (expect "wider without it" (> (right) (+ beside 100)) #t)))
         (check "Delete takes a selected picture away, and Undo brings it back"
                (lambda (hl el)
                  (define v (part el 'view))
                  (define before (editor-state-string (text-view-document v)))
                  (define at (sub1 (caar (regexp-match-positions (regexp-quote (list-ref story-lines 1)) before))))
                  (focus-on! hl v) (text-view-select! v at (add1 at)) (headless-frame! hl)
                  (headless-key! hl 'backspace) (headless-frame! hl)
                  (expect "gone" (string-length (editor-state-string (text-view-document v))) (sub1 (string-length before)))
                  (headless-key! hl #\z #:mods (list (shortcut-mod))) (headless-frame! hl)
                  (expect "back" (editor-state-string (text-view-document v)) before))))))

(define paper-pages (list pages-page sections-page notes-page story-page))
