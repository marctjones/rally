#lang racket/base
;; The page of a record. There is no mode for changing the form: a press on a field's name shows what the field is, a drag of the name
;; moves it, and a line below makes a new one. A page of the past shows the same, and nothing on it can be changed.
(require racket/contract/base racket/list racket/string
         (except-in "../../../rally/main.rkt" step-number) "../../../rally/element.rkt" "../../../rally/transfer.rkt" "../../../rally-kit/card.rkt" (only-in "../../../rally/draw.rkt" rect-w rect-y rect-h)
         "../../../rally/objects.rkt" "../../../rally/work.rkt"
         "../base/things.rkt" "../base/formula.rkt" "../base/past.rkt" "model.rkt" "making.rkt" "book.rkt")
(provide (contract-out [record-page (->* (book?) (#:against (or/c #f book?) #:called string?) element?)] [find-page (-> book? element?)] [clock-text (-> real? string?)]))

(define gap 14)
(define line-height 52)
(define columns (for/list ([_ (in-range grid-columns)]) (fr 1)))

;; against: another book of nearly the same file, and what it is called. Where a field says something else there, that is said below it.
(define (record-page b #:against [other #f] #:called [other-name "There"])
  (define current (book-current b))
  (define there? (signal-map thing? current))
  (define (tell proc) (computed (lambda () (define r (signal-ref current)) (if r (proc (signal-ref (book-value b)) r) ""))))
  (define title (tell (lambda (s r) (record-title s (thing-id r)))))
  (define made
    (tell (lambda (s r)
            (define id (thing-id r))
            (define last-one (findf (lambda (m) (and (moment-stands? m) (member id (moment-touched m)))) (work-past (signal-ref (book-state b)))))
            (if last-one (format "Last changed ~a by ~a" (clock-text (moment-time last-one)) (moment-author last-one)) ""))))
  (scroll-area #:grow 1
    (column #:padding 20 #:gap 16 #:align 'stretch
      (card #:padding 20 #:gap 16
        (row #:gap 12 #:align 'end
             (signal-view (book-record b) #:grow 1 (lambda (id) (text title #:style-class 'title #:wrap? #t #:presents (and id (store-thing (now b) id)))))
             (and (not other) (text made #:style-class 'secondary #:font 'caption #:visible? there?)))
        (text (signal-map (lambda (id) (if (and other id) "There is no such record here." "No record yet. Press + for a new one.")) (book-record b)) #:style-class 'secondary #:visible? (signal-map not there?))
        (fields b #:against (and other (cons other-name other)))
        (and (book-live? b) (line-for "Add a field: a name, or Deposit = Total / 2, or Late if Due is before 2027-03-18" "New field" (lambda (t) (make-field! b (signal-peek (book-table b)) t)))))
      (related b))))

;; A line that makes something out of what is typed when Return is pressed. make! answers an off-because when it can't.
(define (line-for placeholder name make! #:width [width #f])
  (define typed (signal ""))
  (define wrong (signal #f))
  (column #:gap 4 #:align 'stretch
          (text-field typed #:name name #:placeholder placeholder #:problem wrong
                      #:on-change (lambda (t) (signal-set! typed t) (signal-set! wrong #f))
                      #:on-enter (lambda (t) (define r (make! t)) (signal-set! wrong (and (off-because? r) (off-because-why r))) (unless (off-because? r) (signal-set! typed ""))))
          (text (signal-map (lambda (w) (or w "")) wrong) #:foreground 'error #:wrap? #t #:live 'polite #:visible? (signal-map string? wrong))))
(provide line-for)

;; ---- the fields -------------------------------------------------------------------------------------

(struct held (id left))          ; the name of a field that is being dragged, and where in its box the pointer is
(define (steady find)
  (define last #f)
  (computed (lambda () (define v (find)) (when v (set! last v)) last)))
(define (fields b #:find? [find? #f] #:against [other #f])
  (define shape (signal-map (lambda (ps) (sort (for/list ([p (in-list ps)]) (list (part-id p) (field-type (part-field p)) (field-to (part-field p)))) string<? #:key car)) (book-parts b)))
  (signal-view shape #:align-self 'stretch (lambda (shape) (board b (map car shape) find? other))))

(define (board b ids find? other)
  (define places (map part-id (signal-peek (book-parts b))))
  (define boxes
    (for/hash ([id (in-list ids)])
      (define p (steady (lambda () (findf (lambda (p) (equal? id (part-id p))) (signal-ref (book-parts b))))))
      (values id (if find? (wanted-box b id p) (box-of b id p other)))))
  ;; the line of the form that a point is on: rows are as high as what is in them, so the boxes tell
  (define (row-at y)
    (define spans (for/list ([p (in-list (signal-peek (book-parts b)))]) (define r (element-bounds (hash-ref boxes (part-id p)))) (cons (part-row p) (+ (rect-y r) (rect-h r) (/ gap 2)))))
    (define on (filter (lambda (s) (< y (cdr s))) spans))
    (if (null? on) (add1 (apply max (map car spans))) (apply min (map car on))))
  (define (column-at x) (inexact->exact (round (/ x (/ (+ (rect-w (element-bounds it)) gap) grid-columns)))))
  (define it
    (apply grid #:name "Fields" #:columns columns #:rows (signal-map rows-to-fill (book-parts b)) #:column-gap gap #:row-gap gap
           #:drop (and (book-live? b) (not find?) (drop-target #:over (lambda (e) (and (held? (drag-data-value (drop-event-data e))) 'move))
                                          #:on-drop (lambda (e _) (define h (drag-data-value (drop-event-data e)))
                                                      (move-box! b (held-id h) (row-at (drop-event-y e)) (column-at (- (drop-event-x e) (held-left h)))))))
           (for/list ([id (in-list (sort ids < #:key (lambda (id) (or (index-of places id) 0))))]) (hash-ref boxes id))))
  it)
(define (rows-to-fill ps)
  (define n (for/fold ([n 1]) ([p (in-list ps)]) (max n (+ (part-row p) (part-lines p)))))
  (define single (for/hash ([p (in-list ps)] #:when (= 1 (part-lines p))) (values (part-row p) #t)))
  (define run-through (for*/hash ([p (in-list ps)] [i (in-range (part-lines p))]) (values (+ i (part-row p)) #t)))
  (for/list ([i (in-range n)]) (if (or (hash-ref single i #f) (not (hash-ref run-through i #f))) auto (px line-height))))

(define (find-page b) (scroll-area #:grow 1 (column #:padding 20 #:align 'stretch (card #:padding 20 (fields b #:find? #t)))))
;; The same box on an empty form: what is typed in it is looked for
(define (wanted-box b id p)
  (define f (part-field (signal-peek p)))
  (column #:key id #:gap 3 #:align 'stretch
          #:grid-row (signal-map part-row p) #:grid-column (signal-map part-column p) #:column-span (signal-map part-width p) #:row-span (signal-map part-lines p)
          (text (field-label f) #:font 'caption #:style-class 'secondary #:height 18)
          (text-field (signal-map (lambda (h) (hash-ref h (field-id f) "")) (book-wanted b)) #:name (field-label f) #:placeholder "Anything"
                      #:on-change (lambda (t) (signal-update! (book-wanted b) (lambda (h) (hash-set h (field-id f) t)))) #:on-enter (lambda (_) (leave-mode! b)))))
(define (box-of b id p other)
  (define f (part-field (signal-peek p)))
  (define its-field (signal-map part-field p))
  (define label (signal-map field-label its-field))
  (define chosen? (signal-map (lambda (c) (equal? c id)) (book-part b)))
  (define (step! rows columns) (lambda () (define q (signal-peek p)) (move-box! b id (+ (part-row q) rows) (+ (part-column q) columns))))
  (define (grow! by) (lambda () (define q (signal-peek p)) (size-box! b id (+ (part-width q) by) (part-lines q))))
  (column #:key id #:gap 3 #:align 'stretch
          #:grid-row (signal-map part-row p) #:grid-column (signal-map part-column p) #:column-span (signal-map part-width p) #:row-span (signal-map part-lines p)
          (if (book-live? b)
              (button #:align-self 'start #:style-class (signal-map (lambda (on?) (if on? 'accent 'subtle)) chosen?) #:min-height 18 #:height 18 #:padding-x 4 #:cursor 'grab
                      #:name (signal-map (lambda (l) (format "~a: what this field is" l)) label)
                      #:tooltip "Press to see or change the field. Drag to move it; the arrow keys move it too."
                      #:presents f #:action (lambda () (choose-field! b id))
                      #:drag (lambda (x _y) (choose-field! b id) (drag (drag-data #:value (held id x)) #:actions '(move) #:within-window? #t))
                      #:keys (hash 'left (step! 0 -1) 'right (step! 0 1) 'up (step! -1 0) 'down (step! 1 0) '(shift left) (grow! -1) '(shift right) (grow! 1))
                      (text label #:font 'caption #:foreground (signal-map (lambda (on?) (if on? 'on-accent 'text-2)) chosen?)))
              (text label #:font 'caption #:style-class 'secondary #:height 18))
          (cond [(worked-out? f) (result-box b id its-field)]
                [(book-live? b) (value-box b f its-field p)]
                [else (past-box b p its-field)])
          (and other (otherwise-line b (cdr other) (car other) its-field))))
;; What the same field of the same record says in the other book, if that is something else
(define (otherwise-line b other name its-field)
  (define said
    (computed (lambda ()
                (define-values (f r) (values (signal-ref its-field) (signal-ref (book-current b))))
                (define v (signal-ref (book-value other)))
                (define-values (old g) (values (and r (store-thing v (thing-id r))) (field-of v (field-id f))))
                (define words (if (and old g) (record-text v old g) ""))
                (and r (not (string=? words (record-text (signal-ref (book-value b)) r f))) (format "~a: ~a" name (if (string=? words "") "empty" words))))))
  (text (signal-map (lambda (t) (or t "")) said) #:font 'caption #:foreground 'caution #:visible? (signal-map string? said)))

(define (record-id b) (let ([r (signal-peek (book-current b))]) (and r (thing-id r))))

;; What a field held is only read. No text in the grid is wrapped, as its columns would then collapse at some widths (rally #731).
(define (past-box b p its-field)
  (define words (computed (lambda () (define s (signal-ref (book-value b))) (define r (signal-ref (book-current b))) (define t (if r (record-text s r (signal-ref its-field)) "")) (if (string=? t "") "–" t))))
  (if (equal? "long" (field-type (signal-peek its-field)))
      (text-area words #:name (signal-map field-label its-field) #:read-only? #t #:height (long-height p) #:recognizers (names-known b))
      (text words #:min-height 22)))
;; The name of any record, written in a longer text, is that record: its menu is there, and it says where it is mentioned (below)
(define (names-known b)
  (signal-map (lambda (s) (define names (record-names s)) (if (hash-empty? names) '() (list (recognizer (sort (hash-keys names) string<?) (lambda (letters) (hash-ref names letters #f)) #:name (lambda (r) (record-title s (thing-id r)))))))
              (book-value b)))
(define (long-height p) (signal-map (lambda (p) (- (* (part-lines p) (+ line-height gap)) gap 21)) p))

;; A field that is worked out: a press shows how. What is missing, or wrong, is said in the box itself.
(define (result-box b id its-field)
  (define result (computed (lambda () (define s (signal-ref (book-value b))) (define r (signal-ref (book-current b))) (and r (store-thing s (thing-id r)) (record-how s (thing-id r) (signal-ref its-field))))))
  (define (words h) (cond [(not h) ""] [(problem? (how-value h)) (problem-words (how-value h))] [(eq? 'empty (how-value h)) (or (how-note h) "Nothing yet")] [else (value->words (how-value h))]))
  (define (ink h) (cond [(not h) 'text] [(problem? (how-value h)) 'error] [(eq? 'empty (how-value h)) 'text-2] [else 'text]))
  (define shown (text (signal-map words result) #:foreground (signal-map ink result) #:font (signal-map (lambda (h) (if (and h (not (problem? (how-value h))) (not (eq? 'empty (how-value h)))) 'body-strong 'body)) result) #:wrap? (book-live? b) #:grow 1))
  ;; a number, a date, or nothing yet: a person may type what it should be
  (define wanted? (signal-map (lambda (h) (and h (let ([v (how-value h)]) (or (eq? 'empty v) (rational? v) (and (date->days v) #t))))) result))
  (define (typed-field)
    (row #:gap 6 #:align 'center (text "=" #:style-class 'secondary) (its-text)))
  (define (its-text)
    (define its-goal
      (computed (lambda () (define g (signal-ref (book-goal b))) (define r (signal-ref (book-current b)))
                  (and g r (equal? (goal-record g) (thing-id r)) (equal? (goal-field g) (field-id (signal-ref its-field))) (goal-words g)))))
    (define wrong (signal #f))
    (text-field #:grow 1 (computed (lambda () (or (signal-ref its-goal) (let ([h (signal-ref result)]) (if (and h (not (eq? 'empty (how-value h)))) (words h) "")))))
                #:name (signal-map field-label its-field) #:placeholder (signal-map (lambda (h) (if (and h (eq? 'empty (how-value h))) (words h) "")) result) #:problem wrong
                #:tooltip "Worked out. Type what it should be, and see what would have to change."
                #:on-change (lambda (t) (signal-set! wrong #f) (choose-field! b id) (aim! b (record-id b) (signal-peek its-field) t))
                #:on-enter (lambda (t) (when (signal-peek its-goal) (define r (reach! b (record-id b) (signal-peek its-field) t)) (when (off-because? r) (signal-set! wrong (off-because-why r)) (say! b (off-because-why r)))))))
  (if (book-live? b)
      (signal-view wanted? #:align-self 'stretch
        (lambda (wanted?)
          (if wanted? (typed-field)
              (button #:center? #f #:align-self 'stretch #:min-width 0 #:name (signal-map (lambda (f h) (format "~a, ~a: how it came about" (field-label f) (words h))) its-field result) #:action (lambda () (choose-field! b id)) shown))))
      shown))

(define (value-box b f its-field p)
  (define value (computed (lambda () (define r (signal-ref (book-current b))) (if r (thing-field r (field-key f)) ""))))
  (define words (computed (lambda () (value-text (signal-ref (book-value b)) (signal-ref its-field) (signal-ref value)))))
  (define name (signal-map field-label its-field))
  (define any? (signal-map thing? (book-current b)))
  (define (put! v #:whole? [whole? #f]) (let ([id (record-id b)]) (when id (edit! b id (signal-peek its-field) v #:whole? whole?))))
  (case (field-type f)
    [("yes-no") (checkbox (signal-map (lambda (v) (if (eq? v #t) "Yes" "No")) value) #:name name #:enabled? any? #:checked? (signal-map (lambda (v) (eq? v #t)) value) #:on-change (lambda (v) (put! v #:whole? #t)))]
    [("long") (text-area words #:name name #:enabled? any? #:height (long-height p) #:recognizers (names-known b) #:on-change put!)]
    [("choice")
     (signal-view (computed (lambda () (define v (signal-ref value)) (remove-duplicates (append '("") (field-choices (signal-ref its-field)) (if (string? v) (list v) '()))))) #:align-self 'stretch
                  (lambda (options) (choice options #:name name #:enabled? any? #:selected value #:align-self 'stretch #:label (lambda (v) (if (equal? v "") "None" v)) #:on-change (lambda (v) (put! v #:whole? #t)))))]
    [("link") (link-box b f its-field value name any?)]
    [("number" "date")
     (text-field value #:name name #:enabled? any? #:placeholder (if (equal? "date" (field-type f)) "Year-month-day" "") #:format (lambda (v) (value-text (now b) f v))
                 #:parse (lambda (t) (define wrong (text-problem f t)) (if wrong (invalid wrong) (text->value (now b) f t)))
                 #:on-change put!)]
    [else (text-field words #:name name #:enabled? any? #:on-change put!)]))

;; A name is typed. One that is there leads to its record; another becomes a new record when Return is pressed or the field is left.
(define (link-box b f its-field value name any?)
  (define words (computed (lambda () (value-text (signal-ref (book-value b)) (signal-ref its-field) (signal-ref value)))))
  (define typed (signal #f))               ; #f, or (cons a record's id what is typed for it)
  (define to (field-to f))
  (define titles (computed (lambda () (define s (signal-ref (book-value b))) (sort (map (lambda (r) (record-title s (thing-id r))) (table-records s to)) string-ci<?))))
  (define (finish!)
    (define t (signal-peek typed))
    (when t
      (signal-set! typed #f)
      (lead-to! b (car t) (signal-peek its-field) (cdr t))))
  (define new?
    (computed (lambda () (define t (signal-ref typed))
                (and t (not (string=? "" (string-trim (cdr t)))) (not (findf (lambda (n) (string-ci=? n (string-trim (cdr t)))) (signal-ref titles)))
                     (format "New in ~a: Return makes it" (table-name (signal-ref (book-value b)) to))))))
  (column #:gap 3 #:align 'stretch
    (row #:gap 4 #:align 'center
         (combo-box (computed (lambda () (define t (signal-ref typed)) (define r (signal-ref (book-current b))) (if (and t r (equal? (car t) (thing-id r))) (cdr t) (signal-ref words)))) titles
                    #:grow 1 #:name name #:enabled? any? #:placeholder (format "A name in ~a" (table-name (now b) to))
                    #:on-change (lambda (t) (define id (record-id b)) (when id (signal-set! typed (cons id t))))
                    #:on-choose (lambda (t) (define id (record-id b)) (when id (signal-set! typed (cons id t)) (finish!)))
                    #:on-enter (lambda (_) (finish!)) #:on-leave finish!)
         (icon-button 'arrow-right #:name (signal-map (lambda (n) (format "Go to this ~a" (string-downcase n))) name)
                      #:enabled? (signal-map (lambda (v) (and (string? v) (not (string=? v "")))) value)
                      #:action (lambda () (go-to! b (signal-peek value)))))
    (text (signal-map (lambda (n) (or n "")) new?) #:font 'caption #:foreground 'accent #:visible? (signal-map string? new?))))

;; ---- what leads here --------------------------------------------------------------------------------

(define shown-fields 3)
;; For each field elsewhere that leads to this record: those records, with some of their fields, and a line to add one
(define (related b)
  (define ways
    (computed (lambda ()
                (define s (signal-ref (book-value b)))
                (define table (signal-ref (book-table b)))
                (for*/list ([t (in-list (tables s))] [f (in-list (table-fields s (thing-id t)))] #:when (and (equal? "link" (field-type f)) (equal? table (field-to f)))) (cons (thing-id t) (field-id f))))))
  (column #:gap 16 #:align 'stretch
    (signal-view ways #:align-self 'stretch
      (lambda (ways) (column #:gap 16 #:align 'stretch (for/list ([w (in-list ways)]) (related-card b (car w) (cdr w))))))
    (mentioned-card b)))
(define (mentioned-card b)
  (define rows (computed (lambda () (define r (signal-ref (book-current b))) (if r (mentions (signal-ref (book-value b)) (thing-id r)) '()))))
  (card #:padding 20 #:gap 8 #:visible? (signal-map pair? rows)
    (text (signal-map (lambda (rs) (format "Mentioned in (~a)" (length rs))) rows) #:font 'body-strong)
    (signal-view rows #:align-self 'stretch (lambda (rs) (column #:gap 6 #:align 'stretch (for/list ([r (in-list rs)]) (record-name b r)))))))
;; A record's name, wherever it stands on its own: a press goes there, and its menu has the rest
(define (record-name b r) (text (text-link (record-title (now b) (thing-id r)) (lambda () (go-to! b (thing-id r)))) #:presents r))
(define (related-card b table way)
  (define rows
    (computed (lambda ()
                (define s (signal-ref (book-value b))) (define r (signal-ref (book-current b))) (define f (field-of s way))
                (if (and r f) (filter (lambda (x) (equal? (thing-id r) (thing-field x (field-key f)))) (table-records s table)) '()))))
  (define heading (signal-map (lambda (s rs) (format "~a~a (~a)" (table-name s table) (let ([f (field-of s way)]) (if (and f (equal? table (field-to f))) (format ", by ~a" (field-label f)) "")) (length rs))) (book-value b) rows))
  (card #:padding 20 #:gap 8 #:visible? (signal-map thing? (book-current b))
    (text heading #:font 'body-strong)
    (signal-view (computed (lambda () (list (signal-ref (book-value b)) (signal-ref rows)))) #:align-self 'stretch
      (lambda (both)
        (define s (first both))
        ;; those that tell most at a glance: results, numbers, lists and days before texts
        (define (weight f) (case (field-type f) [("formula" "rule") 0] [("number") 1] [("choice") 2] [("date") 3] [("text") 4] [else 9]))
        (define others (filter (lambda (f) (and (not (equal? way (field-id f))) (< (weight f) 9))) (let ([fs (table-fields s table)]) (if (pair? fs) (cdr fs) '()))))
        (define chosen (let ([some (take (sort others < #:key weight) (min shown-fields (length others)))]) (filter (lambda (f) (memq f some)) others)))
        (define (wide f) (if (member (field-type f) '("text" "choice")) 140 96))
        (column #:gap 6 #:align 'stretch
          (if (and (pair? (second both)) (pair? chosen))
              (row #:gap 12 (text "" #:grow 1) (for/list ([f (in-list chosen)]) (text (field-label f) #:font 'caption #:style-class 'secondary #:width (wide f) #:align 'end)))
              #f)
          (for/list ([r (in-list (second both))])
            (row #:gap 12 #:align 'center
                 (row #:grow 1 (record-name b r))
                 (for/list ([f (in-list chosen)])
                   (define t (if (and (equal? "formula" (field-type f)) (eq? 'empty (how-value (record-how s (thing-id r) f)))) "–" (record-text s r f)))
                   (text t #:width (wide f) #:align 'end)))))))
    (and (book-live? b)
         (line-for (format "Add to ~a: type a name" (string-downcase (table-name (now b) table))) (format "New in ~a" (table-name (now b) table))
                   (lambda (t) (define id (record-id b)) (define f (field-of (now b) way)) (when (and id f) (add-related! b id f t)) #f)))))

(define (clock-text seconds)
  (define t (seconds->date seconds #f))
  (define (two n) (if (< n 10) (format "0~a" n) n))
  (format "~a ~a, ~a:~a" (date-day t) (vector-ref #("Jan" "Feb" "Mar" "Apr" "May" "Jun" "Jul" "Aug" "Sep" "Oct" "Nov" "Dec") (sub1 (date-month t))) (two (date-hour t)) (two (date-minute t))))
