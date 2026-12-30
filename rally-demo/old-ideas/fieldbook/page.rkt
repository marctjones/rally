#lang racket/base
;; The page of a record. There is no mode for changing the form: a press on a field's name shows what the field is, a drag of the name
;; moves it, and a line below makes a new one. A page of the past shows the same, and nothing on it can be changed.
(require racket/contract/base racket/list racket/string
         (except-in "../../../rally/main.rkt" step-number) "../../../rally/element.rkt" "../../../rally/transfer.rkt" "../../../rally-kit/card.rkt" (only-in "../../../rally/draw.rkt" rect-w rect-y rect-h)
         (except-in "../base/store.rkt" state/c) "../base/formula.rkt" "../records/model.rkt" "../records/desk.rkt" (only-in "../records/window.rkt" clock-text) "making.rkt" "book.rkt")
(provide (contract-out [record-page (-> book? desk? boolean? element?)]))

(define gap 14)
(define line-height 52)
(define columns (for/list ([_ (in-range grid-columns)]) (fr 1)))

;; d is the book's own desk when live? and one of the past otherwise
(define (record-page b d live?)
  (define current (desk-current d))
  (define there? (signal-map thing? current))
  (define (tell proc) (computed (lambda () (define r (signal-ref current)) (if r (proc (signal-ref (desk-store d)) r) ""))))
  (define title (tell (lambda (s r) (record-title s (thing-id r)))))
  (define made
    (tell (lambda (s r)
            (define id (thing-id r))
            (define steps (filter (lambda (x) (ormap (lambda (c) (equal? id (change-id c))) (step-changes x))) (store-steps s)))
            (define last-one (and (pair? steps) (first steps)))
            (if last-one (format "Last changed ~a by ~a" (clock-text (step-time last-one)) (step-author last-one)) ""))))
  (scroll-area #:grow 1
    (column #:padding 20 #:gap 16 #:align 'stretch
      (card #:padding 20 #:gap 16
        (row #:gap 12 #:align 'end
             (text title #:style-class 'title #:grow 1 #:wrap? #t #:visible? there?)
             (text made #:style-class 'secondary #:font 'caption #:visible? there?))
        (text "No record yet. Press + for a new one." #:style-class 'secondary #:visible? (signal-map not there?))
        (fields b d live?)
        (and live? (line-for "Add a field: a name, or a name = a formula, such as Deposit = Total / 2" "New field" (lambda (t) (make-field! b t)))))
      (related b d live?))))

;; A line that makes something out of what is typed when Return is pressed. make! answers what is wrong, or #f.
(define (line-for placeholder name make! #:width [width #f])
  (define typed (signal ""))
  (define wrong (signal #f))
  (column #:gap 4 #:align 'stretch
          (text-field typed #:name name #:placeholder placeholder #:problem wrong
                      #:on-change (lambda (t) (signal-set! typed t) (signal-set! wrong #f))
                      #:on-enter (lambda (t) (define problem (make! t)) (signal-set! wrong (and (string? problem) problem)) (unless (string? problem) (signal-set! typed ""))))
          (text (signal-map (lambda (w) (or w "")) wrong) #:foreground 'error #:wrap? #t #:live 'polite #:visible? (signal-map string? wrong))))
(provide line-for)

;; ---- the fields -------------------------------------------------------------------------------------

(struct held (id left))          ; the name of a field that is being dragged, and where in its box the pointer is
(define (steady find)
  (define last #f)
  (computed (lambda () (define v (find)) (when v (set! last v)) last)))
(define (fields b d live?)
  (define shape (signal-map (lambda (ps) (sort (for/list ([p (in-list ps)]) (list (part-id p) (field-type (part-field p)) (field-to (part-field p)))) string<? #:key car)) (desk-parts d)))
  (signal-view shape #:align-self 'stretch (lambda (shape) (board b d live? (map car shape)))))

(define (board b d live? ids)
  (define places (map part-id (signal-peek (desk-parts d))))
  (define boxes
    (for/hash ([id (in-list ids)])
      (define p (steady (lambda () (findf (lambda (p) (equal? id (part-id p))) (signal-ref (desk-parts d))))))
      (values id (box-of b d live? id p))))
  ;; the line of the form that a point is on: rows are as high as what is in them, so the boxes tell
  (define (row-at y)
    (define spans (for/list ([p (in-list (signal-peek (desk-parts d)))]) (define r (element-bounds (hash-ref boxes (part-id p)))) (cons (part-row p) (+ (rect-y r) (rect-h r) (/ gap 2)))))
    (define on (filter (lambda (s) (< y (cdr s))) spans))
    (if (null? on) (add1 (apply max (map car spans))) (apply min (map car on))))
  (define (column-at x) (inexact->exact (round (/ x (/ (+ (rect-w (element-bounds it)) gap) grid-columns)))))
  (define it
    (apply grid #:name "Fields" #:columns columns #:rows (signal-map rows-to-fill (desk-parts d)) #:column-gap gap #:row-gap gap
           #:drop (and live? (drop-target #:over (lambda (e) (and (held? (drag-data-value (drop-event-data e))) 'move))
                                          #:on-drop (lambda (e _) (define h (drag-data-value (drop-event-data e)))
                                                      (move-box! d (held-id h) (row-at (drop-event-y e)) (column-at (- (drop-event-x e) (held-left h)))))))
           (for/list ([id (in-list (sort ids < #:key (lambda (id) (or (index-of places id) 0))))]) (hash-ref boxes id))))
  it)
(define (rows-to-fill ps)
  (define n (for/fold ([n 1]) ([p (in-list ps)]) (max n (+ (part-row p) (part-lines p)))))
  (define single (for/hash ([p (in-list ps)] #:when (= 1 (part-lines p))) (values (part-row p) #t)))
  (define run-through (for*/hash ([p (in-list ps)] [i (in-range (part-lines p))]) (values (+ i (part-row p)) #t)))
  (for/list ([i (in-range n)]) (if (or (hash-ref single i #f) (not (hash-ref run-through i #f))) auto (px line-height))))

(define (box-of b d live? id p)
  (define f (part-field (signal-peek p)))
  (define now (signal-map part-field p))
  (define label (signal-map field-label now))
  (define chosen? (signal-map (lambda (c) (equal? c id)) (desk-part d)))
  (define (step! rows columns) (lambda () (define q (signal-peek p)) (move-box! d id (+ (part-row q) rows) (+ (part-column q) columns))))
  (define (grow! by) (lambda () (define q (signal-peek p)) (size-box! d id (+ (part-width q) by) (part-lines q))))
  (column #:key id #:gap 3 #:align 'stretch
          #:grid-row (signal-map part-row p) #:grid-column (signal-map part-column p) #:column-span (signal-map part-width p) #:row-span (signal-map part-lines p)
          (if live?
              (button #:align-self 'start #:style-class (signal-map (lambda (on?) (if on? 'accent 'subtle)) chosen?) #:min-height 18 #:height 18 #:padding-x 4 #:cursor 'grab
                      #:name (signal-map (lambda (l) (format "~a: what this field is" l)) label)
                      #:tooltip "Press to see or change the field. Drag to move it; the arrow keys move it too."
                      #:action (lambda () (choose-field! b id))
                      #:drag (lambda (x _y) (choose-field! b id) (drag (drag-data #:value (held id x)) #:actions '(move) #:within-window? #t))
                      #:keys (hash 'left (step! 0 -1) 'right (step! 0 1) 'up (step! -1 0) 'down (step! 1 0) '(shift left) (grow! -1) '(shift right) (grow! 1))
                      (text label #:font 'caption #:foreground (signal-map (lambda (on?) (if on? 'on-accent 'text-2)) chosen?)))
              (text label #:font 'caption #:style-class 'secondary #:height 18))
          (cond [(equal? "formula" (field-type f)) (result-box b d live? id now)]
                [live? (value-box b d f now p)]
                [else (past-box d p now)])))

(define (record-id d) (let ([r (signal-peek (desk-current d))]) (and r (thing-id r))))

;; What a field held is only read. No text in the grid is wrapped, as its columns would then collapse at some widths (rally #731).
(define (past-box d p now)
  (define words (computed (lambda () (define s (signal-ref (desk-store d))) (define r (signal-ref (desk-current d))) (define t (if r (record-text s r (signal-ref now)) "")) (if (string=? t "") "–" t))))
  (if (equal? "long" (field-type (signal-peek now)))
      (text-area words #:name (signal-map field-label now) #:read-only? #t #:height (long-height p))
      (text words #:min-height 22)))
(define (long-height p) (signal-map (lambda (p) (- (* (part-lines p) (+ line-height gap)) gap 21)) p))

;; A field that is worked out: a press shows how. What is missing, or wrong, is said in the box itself.
(define (result-box b d live? id now)
  (define result (computed (lambda () (define s (signal-ref (desk-store d))) (define r (signal-ref (desk-current d))) (and r (store-thing s (thing-id r)) (record-how s (thing-id r) (signal-ref now))))))
  (define (words h) (cond [(not h) ""] [(problem? (how-value h)) (problem-words (how-value h))] [(eq? 'empty (how-value h)) (or (how-note h) "Nothing yet")] [else (value->words (how-value h))]))
  (define (ink h) (cond [(not h) 'text] [(problem? (how-value h)) 'error] [(eq? 'empty (how-value h)) 'text-2] [else 'text]))
  (define shown (text (signal-map words result) #:foreground (signal-map ink result) #:font (signal-map (lambda (h) (if (and h (not (problem? (how-value h))) (not (eq? 'empty (how-value h)))) 'body-strong 'body)) result) #:wrap? live? #:grow 1))
  (if live?
      (button #:center? #f #:align-self 'stretch #:min-width 0 #:name (signal-map (lambda (f h) (format "~a, ~a: how it came about" (field-label f) (words h))) now result) #:action (lambda () (choose-field! b id)) shown)
      shown))

(define (value-box b d f now p)
  (define value (computed (lambda () (define r (signal-ref (desk-current d))) (if r (thing-field r (field-key f)) ""))))
  (define words (computed (lambda () (value-text (signal-ref (desk-store d)) (signal-ref now) (signal-ref value)))))
  (define name (signal-map field-label now))
  (define any? (signal-map thing? (desk-current d)))
  (define (put! v #:whole? [whole? #f]) (let ([id (record-id d)]) (when id (edit! d id (signal-peek now) v #:whole? whole?))))
  (case (field-type f)
    [("yes-no") (checkbox (signal-map (lambda (v) (if (eq? v #t) "Yes" "No")) value) #:name name #:enabled? any? #:checked? (signal-map (lambda (v) (eq? v #t)) value) #:on-change (lambda (v) (put! v #:whole? #t)))]
    [("long") (text-area words #:name name #:enabled? any? #:height (long-height p) #:on-change put!)]
    [("choice")
     (signal-view (computed (lambda () (define v (signal-ref value)) (remove-duplicates (append '("") (field-choices (signal-ref now)) (if (string? v) (list v) '()))))) #:align-self 'stretch
                  (lambda (options) (choice options #:name name #:enabled? any? #:selected value #:align-self 'stretch #:label (lambda (v) (if (equal? v "") "None" v)) #:on-change (lambda (v) (put! v #:whole? #t)))))]
    [("link") (link-box b d f now value name any?)]
    [("number" "date")
     (text-field value #:name name #:enabled? any? #:placeholder (if (equal? "date" (field-type f)) "Year-month-day" "") #:format (lambda (v) (value-text (desk-now d) f v))
                 #:parse (lambda (t) (define wrong (text-problem f t)) (if wrong (invalid wrong) (text->value (desk-now d) f t)))
                 #:on-change put!)]
    [else (text-field words #:name name #:enabled? any? #:on-change put!)]))

;; A name is typed. One that is there leads to its record; another becomes a new record when Return is pressed or the field is left.
(define (link-box b d f now value name any?)
  (define words (computed (lambda () (value-text (signal-ref (desk-store d)) (signal-ref now) (signal-ref value)))))
  (define typed (signal #f))               ; #f, or (cons a record's id what is typed for it)
  (define to (field-to f))
  (define titles (computed (lambda () (define s (signal-ref (desk-store d))) (sort (map (lambda (r) (record-title s (thing-id r))) (table-records s to)) string-ci<?))))
  (define (finish!)
    (define t (signal-peek typed))
    (when t
      (signal-set! typed #f)
      (lead-to! b (car t) (signal-peek now) (cdr t))))
  (define new?
    (computed (lambda () (define t (signal-ref typed))
                (and t (not (string=? "" (string-trim (cdr t)))) (not (findf (lambda (n) (string-ci=? n (string-trim (cdr t)))) (signal-ref titles)))
                     (format "New in ~a: Return makes it" (table-name (signal-ref (desk-store d)) to))))))
  (column #:gap 3 #:align 'stretch
    (row #:gap 4 #:align 'center
         (combo-box (computed (lambda () (define t (signal-ref typed)) (define r (signal-ref (desk-current d))) (if (and t r (equal? (car t) (thing-id r))) (cdr t) (signal-ref words)))) titles
                    #:grow 1 #:name name #:enabled? any? #:placeholder (format "A name in ~a" (table-name (desk-now d) to))
                    #:on-change (lambda (t) (define id (record-id d)) (when id (signal-set! typed (cons id t))))
                    #:on-choose (lambda (t) (define id (record-id d)) (when id (signal-set! typed (cons id t)) (finish!)))
                    #:on-enter (lambda (_) (finish!)) #:on-leave finish!)
         (icon-button 'arrow-right #:name (signal-map (lambda (n) (format "Go to this ~a" (string-downcase n))) name)
                      #:enabled? (signal-map (lambda (v) (and (string? v) (not (string=? v "")))) value)
                      #:action (lambda () (go-to! d (signal-peek value)))))
    (text (signal-map (lambda (n) (or n "")) new?) #:font 'caption #:foreground 'accent #:visible? (signal-map string? new?))))

;; ---- what leads here --------------------------------------------------------------------------------

(define shown-fields 3)
;; For each field elsewhere that leads to this record: those records, with some of their fields, and a line to add one
(define (related b d live?)
  (define ways
    (computed (lambda ()
                (define s (signal-ref (desk-store d)))
                (define table (signal-ref (desk-table d)))
                (for*/list ([t (in-list (tables s))] [f (in-list (table-fields s (thing-id t)))] #:when (and (equal? "link" (field-type f)) (equal? table (field-to f)))) (cons (thing-id t) (field-id f))))))
  (signal-view ways #:align-self 'stretch
    (lambda (ways) (column #:gap 16 #:align 'stretch (for/list ([w (in-list ways)]) (related-card b d live? (car w) (cdr w)))))))
(define (related-card b d live? table way)
  (define rows
    (computed (lambda ()
                (define s (signal-ref (desk-store d))) (define r (signal-ref (desk-current d))) (define f (field-of s way))
                (if (and r f) (filter (lambda (x) (equal? (thing-id r) (thing-field x (field-key f)))) (table-records s table)) '()))))
  (define heading (signal-map (lambda (s rs) (format "~a (~a)" (table-name s table) (length rs))) (desk-store d) rows))
  (card #:padding 20 #:gap 8 #:visible? (signal-map thing? (desk-current d))
    (text heading #:font 'body-strong)
    (signal-view (computed (lambda () (list (signal-ref (desk-store d)) (signal-ref rows)))) #:align-self 'stretch
      (lambda (now)
        (define s (first now))
        ;; those that tell most at a glance: results, numbers, lists and days before texts
        (define (weight f) (case (field-type f) [("formula") 0] [("number") 1] [("choice") 2] [("date") 3] [("text") 4] [else 9]))
        (define others (filter (lambda (f) (and (not (equal? way (field-id f))) (< (weight f) 9))) (let ([fs (table-fields s table)]) (if (pair? fs) (cdr fs) '()))))
        (define chosen (let ([some (take (sort others < #:key weight) (min shown-fields (length others)))]) (filter (lambda (f) (memq f some)) others)))
        (define (wide f) (if (member (field-type f) '("text" "choice")) 140 96))
        (column #:gap 6 #:align 'stretch
          (if (and (pair? (second now)) (pair? chosen))
              (row #:gap 12 (text "" #:grow 1) (for/list ([f (in-list chosen)]) (text (field-label f) #:font 'caption #:style-class 'secondary #:width (wide f) #:align 'end)))
              #f)
          (for/list ([r (in-list (second now))])
            (row #:gap 12 #:align 'center
                 (text (text-link (record-title s (thing-id r)) (lambda () (go-to! d (thing-id r)))) #:grow 1)
                 (for/list ([f (in-list chosen)])
                   (define t (if (and (equal? "formula" (field-type f)) (eq? 'empty (how-value (record-how s (thing-id r) f)))) "–" (record-text s r f)))
                   (text t #:width (wide f) #:align 'end)))))))
    (and live?
         (line-for (format "Add to ~a: type a name" (string-downcase (table-name (desk-now d) table))) (format "New in ~a" (table-name (desk-now d) table))
                   (lambda (t) (define id (record-id d)) (define f (field-of (desk-now d) way)) (when (and id f) (add-related! b id f t)) #f)))))

