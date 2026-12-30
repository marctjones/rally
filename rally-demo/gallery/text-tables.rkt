#lang racket/base
;; The gallery's page of how tables in a text look (rally #628): a form whose rows are as high as they are said to be, with words in the middle or at
;; the bottom of a cell, double, dashed and dotted lines, and the table further in, in the middle or at the end.
(require racket/contract/base racket/list
         "page.rkt" "../../rally/main.rkt" "../../rally/editor.rkt" "../../rally/element.rkt"
         (only-in "../../rally/test.rkt" headless-frame! headless-key! shortcut-mod))
(provide (contract-out [text-table-pages (listof page?)]))

(define before "Application for a place at the workshop\n")
(define between "\nFor the office\n")
(define after "\nThe office answers within two weeks.")
(define form '(("Name" "" "Date") ("Address" "" "") ("What you would like to make, and what you need for it" "" "") ("I have read the rules of the workshop" "" "")))
(define office '(("Received" "Bench" "Key")))

(define kinds '(solid double dashed dotted))
(define places '(top center bottom))
(define aligns '(start center end))
(define (line-of kind) (list (if (eq? kind 'double) 3 1) #f kind))

(define (at-break pos key value) (property-step pos (add1 pos) key value))
(define (form-table d) (text-table-at d (string-length before)))
(define (changed d steps) (rich-text-change (changes-empty (rope-length (rich-text-rope d))) steps))
(define (of-cells t key value) (for*/list ([r (text-table-rows t)] [c (text-table-row-cells r)]) (at-break (text-table-cell-break c) key value)))
(define (of-rows t heights) (for/list ([r (text-table-rows t)] [h heights]) (at-break (text-table-row-break r) 'row-height h)))

(define (new-form)
  (define d0 (text-document (string-append before between after) #:extensions (list (rich-text-extension))))
  (define (written d change)   ; Undo does not take it back: this is how the form starts
    (define tr (rich-text-transaction d change #f #:annotations (list (cons add-to-history-annotation #f))))
    (if tr (apply-transaction d tr) d))
  (define (with d command . args) (let-values ([(change _selection) (apply command (state-rich-text d) args)]) (written d change)))
  (define d1 (written d0 (rich-text-change (changes-empty (editor-state-length d0)) (list (property-step 0 (sub1 (string-length before)) 'heading 2)))))
  (define d2 (with d1 insert-table (+ (string-length before) (string-length between))
                   (table-text office #:column-widths '(110 110 110) #:lines '(none none) #:row-heights '(34) #:indent 40)))
  (define d3 (with d2 insert-table (string-length before)
                   (table-text form #:column-widths '(200 190 110) #:lines (list (line-of 'double) (line-of 'dotted)) #:margins '(3 8 3 8) #:row-heights '(44 44 90 (exactly 26)))))
  (define t (form-table (state-rich-text d3)))
  (define (cell r c) (text-table-cell-break (text-table-cell-ref t r c)))
  (written d3 (changed (state-rich-text d3)
                       (append (of-cells t 'vertical-align 'center)
                               (list (at-break (cell 0 0) 'fill 'control) (at-break (cell 0 2) 'vertical-align 'top) (at-break (cell 2 1) 'cell-margins '(12 24 12 24))
                                     (at-break (cell 3 0) 'cell-top '(1 #f solid)) (at-break (cell 3 1) 'cell-top '(1 #f solid)) (at-break (cell 3 2) 'cell-top '(1 #f solid)))))))

(define (text-tables-view)
  (define document (signal (new-form) #:equal? eq?))
  (define-values (outside inside place align height) (values (signal 'double) (signal 'dotted) (signal 'center) (signal 'start) (signal 44)))
  (define view (text-view document #:key 'view #:name "Form" #:grow 1 #:styled? #t #:on-change (lambda (d _tr) (signal-set! document d))))
  (define (say! steps)      ; steps: of the form's table -> what its breaks say
    (define d (text-view-document view))
    (define rich (state-rich-text d))
    (define t (form-table rich))
    (define tr (and t (rich-text-transaction d (changed rich (steps t)) #f #:annotations (list (cons source-annotation 'person)))))
    (when tr (text-view-dispatch! view tr)))
  (define (of-table t key value) (list (at-break (text-table-break t) key value)))
  (define ((picked now proc) v) (signal-set! now v) (say! (lambda (t) (proc t v))))
  (define (lines t) (of-table t 'table-lines (list (line-of (signal-peek outside)) (line-of (signal-peek inside)))))
  (define (word s) (string-titlecase (symbol->string s)))
  (define (place-word s) (if (eq? s 'center) "Middle" (word s)))
  (column #:gap 8 #:grow 1
          (wrap-row #:gap 8 #:align 'center
                    (text "Around") (choice kinds #:label word #:key 'outside #:name "Lines around the table" #:selected outside #:on-change (picked outside (lambda (t _k) (lines t))))
                    (text "Inside") (choice kinds #:label word #:key 'inside #:name "Lines inside" #:selected inside #:on-change (picked inside (lambda (t _k) (lines t))))
                    (text "Words") (choice places #:label place-word #:key 'place #:name "Where words stand" #:selected place
                                           #:on-change (picked place (lambda (t p) (of-cells t 'vertical-align p))))
                    (text "Table") (choice aligns #:label place-word #:key 'align #:name "Where the table is" #:selected align
                                           #:on-change (picked align (lambda (t a) (of-table t 'table-align a))))
                    (text "Row height") (slider #:key 'height #:name "Row height" #:min 20 #:max 120 #:value height
                                                #:on-change (lambda (h) (signal-set! height h) (say! (lambda (t) (of-rows t (list h h)))))))
          view))

(define text-tables-page
  (page 'text-tables "Tables in text" #:icon 'document
        #:about "A form made of tables. The rows are at least as high as they say, and the last one exactly, so that what does not fit in it is not seen. Words stand at the top, in the middle or at the bottom of a cell, and a cell may have margins of its own. Lines are solid, double, dashed or dotted. The table below has none: who edits sees where its cells are. Copy the form into a word processor, and back."
        #:view text-tables-view
        #:checks
        (list
         (check "typed lines make a row higher only where it says at least"
                (lambda (hl el)
                  (define v (part el 'view))
                  (define (below) (rect-y (text-view-position-rect v (caar (regexp-match-positions #rx"For the office" (editor-state-string (text-view-document v)))))))
                  (define (type-lines! row)     ; how much further down what is below the table goes
                    (define at (text-table-cell-from (text-table-cell-ref (form-table (state-rich-text (text-view-document v))) row 1)))
                    (define was (below))
                    (focus-on! hl v) (text-view-select! v at at) (headless-frame! hl)
                    (for ([_ 4]) (headless-key! hl 'enter)) (headless-frame! hl)
                    (- (below) was))
                  (expect "a row that says at least" (> (type-lines! 1) 20) #t)
                  (expect "one that says exactly" (type-lines! 3) 0.0)))
         (check "a choice goes to the table, and Undo takes it back"
                (lambda (hl el)
                  (define v (part el 'view))
                  (define (align) (hash-ref (text-table-properties (form-table (state-rich-text (text-view-document v)))) 'table-align #f))
                  (define (left) (rect-x (text-view-position-rect v (string-length before))))
                  (define was (left))
                  (focus-on! hl (part el 'align)) (headless-key! hl 'down) (headless-key! hl 'enter) (headless-frame! hl)
                  (expect "in the middle" (align) 'center)
                  (expect "further in" (> (left) was) #t)
                  (focus-on! hl v)
                  (headless-key! hl #\z #:mods (list (shortcut-mod))) (headless-frame! hl)
                  (expect "back" (left) was)))
         (check "the form is copied with its looks"
                (lambda (hl el)
                  (define t (form-table (state-rich-text (text-view-document (part el 'view)))))
                  (define d (state-rich-text (text-view-document (part el 'view))))
                  (define html (styled-text->html (rich-text-slice d (text-table-from t) (text-table-to t))))
                  (expect "its lines, heights and places" (for/and ([words '("3px double" "1px dotted" "height:90px" "vertical-align:middle" "mso-height-rule:exactly")]) (regexp-match? (regexp-quote words) html)) #t))))))
(define text-table-pages (list text-tables-page))
