#lang racket/base
;; The gallery's page of a long text whose rows are of every height (rally #467): its scroll bar goes by how high the text is, not by how
;; many lines or characters it has.
(require racket/contract/base racket/list racket/string
         "page.rkt" "../../rally/main.rkt" "../../rally/editor.rkt" "../../rally/draw.rkt" "../../rally/element.rkt"
         (only-in "../../rally/test.rkt" headless-click! headless-frame! headless-root root-pointer!))
(provide (contract-out [long-text-pages (listof page?)]))

;; The second half has the parts of the first in the other order, so that the line between them is in the middle of the height at any width.
(define halfway "Halfway: as much of the text is above this line as below it.")
(define sentence "A paragraph takes as many rows as the width of the window leaves it, and one with a few words takes one. ")
(define (part-lines i)
  (list (format "Part ~a" (add1 i)) (string-trim (string-append* (make-list (add1 (modulo (* 5 i) 9)) sentence))) "A short line."))
(define half (append-map part-lines (range 24)))
(define table-after 30)     ; lines of a half before its table
(define table (table-text (for/list ([i 12]) (list (format "Row ~a" (add1 i)) (string-append* (make-list (add1 (modulo i 3)) sentence))))
                          #:column-widths '(90 #f)))

(define (long-text)
  (define lines (append half (list halfway) (reverse half)))
  (define d0 (text-document (string-join lines "\n") #:extensions (list (rich-text-extension))))
  ;; from the last to the first, so that the first one's place still holds
  (for/fold ([d d0]) ([line (in-list (list (- (length lines) table-after) table-after))])
    (define-values (change _selection) (insert-table (state-rich-text d) (rope-line->offset (editor-state-text d) line) table))
    (define tr (rich-text-transaction d change #f #:annotations (list (cons add-to-history-annotation #f))))
    (if tr (apply-transaction d tr) d)))
(define (headings t from to)
  (for/list ([line (in-list (rope-lines-in t from to))]
             #:when (regexp-match? #rx"^(Part [0-9]+|Halfway.*)$" (rope-ref-string t (vector-ref line 1) (vector-ref line 2))))
    (style-range (vector-ref line 1) (vector-ref line 2) 'heading)))

(define (long-text-view)
  (define shown (long-text))
  (define document (signal shown #:equal? eq?))
  (define marks (map car (regexp-match-positions* #rx"Part [0-9]+" (editor-state-string shown))))
  (define view
    (text-view document #:key 'view #:name "Long text" #:grow 1 #:decorations headings #:overview? #t
               #:scroll-marks marks
               #:on-change (lambda (d _tr) (signal-set! document d))))
  (define (go-to! position) (text-view-select! view position position) (text-view-scroll-to! view position))
  (column #:gap 8 #:grow 1
          (row #:gap 8 #:align 'center
               (button "Start" #:key 'start #:action (lambda () (go-to! 0)))
               (button "Halfway" #:key 'halfway #:action (lambda () (go-to! (halfway-in view))))
               (button "End" #:key 'end #:action (lambda () (go-to! (rope-length (editor-state-text (text-view-document view)))))))
          view))
(define (halfway-in view) (caar (regexp-match-positions #rx"Halfway" (editor-state-string (text-view-document view)))))

;; Takes the bar's thumb at the top of view v, and calls what with a procedure that drags it so many pixels down from there.
(define (call-with-thumb hl v what)
  (define r (headless-root hl))
  (define b (element-absolute-bounds v))
  (define-values (x y) (values (+ (rect-x b) (rect-w b) -4) (+ (rect-y b) 6)))
  (define (to! type dy) (root-pointer! r type x (+ y dy)) (headless-frame! hl))
  (to! 'pointer-down 0)
  (what (lambda (dy) (to! 'pointer-move dy)))
  (to! 'pointer-up 0))
(define (in-sight? v position) (and (text-view-position-rect v position) #t))

(define long-text-page
  (page 'long-text "Long text" #:icon 'document
        #:about "Headings, paragraphs of one row and of many, and two tables. The scroll bar goes by the height of all this: drag it to the middle, and the line that is halfway shows. An overview beside the bar shows every line, and a press there goes to that place. Marks on the bar are the parts. It stays right while you type and when the window gets wider."
        #:view long-text-view
        #:checks
        (list
         (check "the scroll bar dragged half as far as to the end shows the line that is halfway"
                (lambda (hl el)
                  (define v (part el 'view))
                  (define last-place (rope-length (editor-state-text (text-view-document v))))
                  (define high (rect-h (element-absolute-bounds v)))
                  (expect "in sight at first" (in-sight? v (halfway-in v)) #f)
                  (call-with-thumb
                   hl v
                   (lambda (drag!)
                     (define way (for/first ([dy (in-range 0 high 2)] #:when (begin (drag! dy) (in-sight? v last-place))) dy))
                     (expect "the end is reached" (and way #t) #t)
                     (drag! (/ way 2))
                     (expect "halfway" (in-sight? v (halfway-in v)) #t)))))
         (check "the buttons go to the start, the middle and the end"
                (lambda (hl el)
                  (define v (part el 'view))
                  (define (seen) (map (lambda (p) (in-sight? v p)) (list 0 (halfway-in v) (rope-length (editor-state-text (text-view-document v))))))
                  (expect "seen" (for/list ([key '(halfway end start)]) (click! hl (part el key)) (seen)) '((#f #t #f) (#f #f #t) (#t #f #f)))))
         (check "a press on the overview goes to that place in the text"
                (lambda (hl el)
                  (define v (part el 'view))
                  (define b (element-absolute-bounds v))
                  (expect "in sight at first" (in-sight? v (halfway-in v)) #f)
                  (headless-click! hl (+ (rect-x b) (rect-w b) -48) (+ (rect-y b) (/ (rect-h b) 2)))
                  (headless-frame! hl)
                  (expect "halfway" (in-sight? v (halfway-in v)) #t))))))

(define long-text-pages (list long-text-page))
