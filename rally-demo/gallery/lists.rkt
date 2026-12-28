#lang racket/base
;; The gallery's page of lists and paragraphs (rally #435, #477): an agreement with numbered clauses, borders, tab stops and a Hebrew table.
(require racket/contract/base racket/list racket/string
         "page.rkt" "../../rally/main.rkt" "../../rally/editor.rkt" "../../rally/draw.rkt" "../../rally/element.rkt"
         (only-in "../../rally/test.rkt" headless-frame! headless-key!))
(provide (contract-out [list-pages (listof page?)]))

(define clause (hash 'list-level 1 'list-marker 'decimal 'space-before 6 'line-spacing 1.5))
(define part-of (hash 'list-level 2 'list-marker 'lower-letter 'list-format "(%2)"))
(define boxed (hash 'border-top 1 'border-end 1 'border-bottom 1 'border-start '(4 "#c07000") 'background "#22c07000" 'space-before 10 'space-after 10))
(define priced (hash 'indent-start 24 'tab-stops '((330 decimal dots) (420 end #f))))
(define signed (hash 'space-before 28 'tab-stops '((180 start line) (220 start #f) (400 start line))))
;; Each paragraph with what is said of it. The first word of a heading's hash is its level.
(define paragraphs
  (list
   (cons "An agreement" (hash 'heading 2 'border-bottom 2 'space-after 8))
   (cons "The library lends its rooms on these terms. Type in them, or take a clause out: the numbers follow." (hash))
   (cons "The rooms are open from nine to five, and are left as they were found. What is broken is paid for by whoever broke it." clause)
   (cons "What is lent:" clause)
   (cons "the reading room, with its lamps;" part-of)
   (cons "the map room, on weekdays." part-of)
   (cons "A paragraph between two clauses, which the next one goes on after." (hash 'list-level 1 'list-marker 'none))
   (cons "The prices for a day are" clause)
   (cons "The reading room\t120.50\ta day" priced)
   (cons "The map room\t45\ta day" priced)
   (cons "Both\t1,150.00\ta week" priced)
   (cons "Two paragraphs that say the same of their borders are in one box." boxed)
   (cons "This is the second of them." boxed)
   (cons "Other text ends a list, unless the next item says that it goes on:" (hash))
   (cons "Either side may end this with a month's notice." (hash-set clause 'list-start 'continue))
   (cons "\t\t\t" signed)
   (cons "For the library\tFor the borrower" (hash 'space-after 16 'tab-stops '((220 start #f))))))
(define hebrew '(("חדר" "מחיר") ("חדר קריאה" "120.50") ("חדר מפות" "45")))

(define (new-agreement)
  (define string (string-append (string-join (map car paragraphs) "\n") "\n"))
  (define steps
    (for/fold ([steps '()] [at 0] #:result steps) ([p (in-list paragraphs)])
      (define end (+ at (string-length (car p))))
      (values (append (for/list ([(key value) (in-hash (cdr p))]) (if (eq? key 'heading) (property-step at end key value) (property-step end (add1 end) key value)))
                      steps)
              (add1 end))))
  (define d (text-document string #:extensions (list (rich-text-extension))))
  (define (written d change) (apply-transaction d (rich-text-transaction d change #f #:annotations (list (cons add-to-history-annotation #f)))))
  (define d1 (written d (rich-text-change (changes-empty (string-length string)) steps)))
  (define-values (change _selection) (insert-table (state-rich-text d1) (string-length string) (table-text hebrew #:column-widths '(160 90))))
  (written d1 change))

(define (lists-view)
  (define document (signal (new-agreement) #:equal? eq?))
  (define zoom (signal 1))
  (define below? (signal #t))     ; whether the line behind the table, with which the text ends, shows
  (define view (text-view document #:key 'view #:name "Agreement" #:grow 1 #:styled? #t #:line-after-table? below? #:zoom zoom #:on-zoom (lambda (by) (signal-update! zoom (lambda (z) (max 1/2 (min 3 (* z by))))))
                          #:on-change (lambda (d tr) (signal-set! document d))))
  ;; attributes: of the paragraphs that are selected, from what the first of them has now
  (define (say! attributes)
    (define d (state-rich-text (text-view-document view)))
    (define-values (anchor caret) (text-view-selection view))
    (define-values (from to) (values (min anchor caret) (max anchor caret)))
    (define tr (rich-text-transaction (text-view-document view)
                                      (set-paragraph-attributes d from to (attributes (text-paragraph-attributes (first (text-paragraphs d from to)))))))
    (when tr (text-view-dispatch! view tr)))
  (define (tool key label attributes) (button label #:key key #:action (lambda () (say! attributes))))
  (define ((item marker format) had)
    (define level (hash-ref had 'list-level 1))
    (if (and (hash-ref had 'list-level #f) (eq? marker (hash-ref had 'list-marker 'bullet)))
        (hash 'list-level #f 'list-marker #f 'list-format #f 'list-start #f)
        (hash 'list-level level 'list-marker marker 'list-format (and format (format level)))))
  (define ((deeper by) had)
    (define level (hash-ref had 'list-level #f))
    (if level (hash 'list-level (max 1 (+ level by)) 'list-format #f) (hash)))
  (column #:gap 8 #:grow 1
          (row #:gap 8 #:align 'center
               (tool 'numbers "1, 2, 3" (item 'decimal #f))
               (tool 'letters "(a), (b)" (item 'lower-letter (lambda (level) (format "(%~a)" level))))
               (tool 'bullets "Bullets" (item 'bullet #f))
               (tool 'out "Out" (deeper -1))
               (tool 'in "In" (deeper 1))
               (tool 'go-on "Go on counting" (lambda (had) (hash 'list-start (if (hash-ref had 'list-start #f) #f 'continue))))
               (tool 'box "Box" (lambda (had)
                                  (define width (if (hash-ref had 'border-top #f) #f 1))
                                  (hash 'border-top width 'border-end width 'border-bottom width 'border-start width 'background #f)))
               (tool 'spacing "Double space" (lambda (had) (hash 'line-spacing (if (hash-ref had 'line-spacing #f) #f 2)))))
          (row #:gap 8 #:align 'center
               (text "Zoom")
               (slider #:key 'zoom #:name "Zoom" #:width 160 #:min 1/2 #:max 2 #:step 1/4 #:value zoom #:on-change (lambda (v) (signal-set! zoom v)))
               (checkbox "Line below the table" #:key 'below #:checked? below? #:on-change (lambda (on?) (signal-set! below? on?)))
               (text "Indents, borders and tab stops grow with the letters." #:style-class 'secondary))
          view))

;; ---- what the checks do -----------------------------------------------------------------------------

(define (view-of el) (part el 'view))
(define (agreement el) (state-rich-text (text-view-document (view-of el))))
(define (place-of el words) (caar (regexp-match-positions (regexp-quote words) (editor-state-string (text-view-document (view-of el))))))
(define (marker-at el words) (text-list-marker (agreement el) (place-of el words)))
(define (x-of el words) (rect-x (text-view-position-rect (view-of el) (place-of el words))))
(define (press! hl el key words)
  (define at (place-of el words))
  (text-view-select! (view-of el) at at)
  (headless-frame! hl)
  (click! hl (part el key))
  (headless-frame! hl))

(define lists-page
  (page 'numbered "Lists and layout" #:icon 'list
        #:about "Numbered clauses that count themselves, paragraphs in boxes, tab stops with dots, line spacing, and a table that is read from the right."
        #:view lists-view
        #:checks
        (list
         (check "items are numbered by where they are, and go on after other text where they say so"
                (lambda (_hl el)
                  (expect "the clauses" (for/list ([words (in-list '("The rooms are" "What is lent" "the reading" "the map" "A paragraph" "The prices" "Either side"))]) (marker-at el words))
                          '("1." "2." "(a)" "(b)" #f "3." "4."))))
         (check "a clause that goes takes its number with it"
                (lambda (hl el)
                  (define v (view-of el))
                  (text-view-select! v (place-of el "The rooms are") (place-of el "What is lent"))
                  (text-view-run! v 'delete-back)
                  (headless-frame! hl)
                  (expect "the next" (map (lambda (words) (marker-at el words)) '("What is lent" "The prices" "Either side")) '("1." "2." "3."))
                  (text-view-run! v 'undo)
                  (headless-frame! hl)
                  (expect "and back" (marker-at el "Either side") "4.")))
         (check "the buttons make items and take them away"
                (lambda (hl el)
                  (press! hl el 'numbers "Other text")
                  (expect "numbered" (marker-at el "Other text") "1.")
                  (press! hl el 'in "Other text")
                  (press! hl el 'letters "Other text")
                  (expect "lettered" (marker-at el "Other text") "(a)")
                  (press! hl el 'letters "Other text")
                  (expect "text again" (marker-at el "Other text") #f)))
         (check "numbers stand with their decimal signs one below another"
                (lambda (_hl el)
                  (define signs (list (x-of el ".50\ta day") (x-of el "\ta day\nBoth") (x-of el ".00\ta week")))
                  (expect "at one place" (andmap (lambda (x) (< (abs (- x (first signs))) 2)) signs) #t)))
         (check "indents follow the zoom"
                (lambda (hl el)
                  (define (indent) (- (x-of el "What is lent") (x-of el "The library lends")))
                  (define before (indent))
                  (focus-on! hl (part el 'zoom))
                  (headless-key! hl 'end)
                  (headless-frame! hl)
                  (expect "twice as far" (< (abs (- (indent) (* 2 before))) 2) #t))))))

(define list-pages (list lists-page))
