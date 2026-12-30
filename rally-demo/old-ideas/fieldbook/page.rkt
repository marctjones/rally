#lang rally
;; The page of a record. There is no mode for changing the form: a press on a field's name shows what the field is, a drag of the name
;; moves it, and a line below makes a new one. A page of the past shows the same, and nothing on it can be changed.
(require (only-in rally/element element-bounds) rally/transfer (only-in rally/draw rect-w rect-y rect-h) (only-in rally/objects recognizer) rally-kit/card
         "../base/things.rkt" "../base/formula.rkt" "../base/past.rkt" (except-in "model.rkt" part) "making.rkt" "book.rkt" "commands.rkt")          ; part: here a piece of the window
(provide record-page find-page line-for wrong-line clock-text)

(define gap 14)
(define line-height 52)
(define columns (for/list ([_ (in-range grid-columns)]) (fr 1)))

;; against: another book of nearly the same file, and what it is called. Where a field says something else there, that is said below it.
(part (record-page b #:against [other #f] #:called [other-name "There"])
  (state s #:from (book-value b))
  (state work #:from (book-state b))
  (state record #:from (book-record b))
  (state current #:from (book-current b))
  (derived made
    (let* ([id (and current (thing-id current))] [m (and id (findf (lambda (m) (and (moment-stands? m) (member id (moment-touched m)))) (work-past work)))])
      (if m (format "Last changed ~a by ~a" (clock-text (moment-time m)) (moment-author m)) "")))
  (scroll-area #:grow 1
    (column #:padding 20 #:gap 16
      (card #:padding 20 #:gap 16
        (row #:gap 12 #:align 'end
          (text (if current (record-title s record) "") #:grow 1 #:style-class 'title #:wrap? #t #:presents current)
          (unless other (text made #:style-class 'secondary #:font 'caption #:visible? (and current #t))))
        (unless current (text (if (and other record) "There is no such record here." "No record yet. Press + for a new one.") #:style-class 'secondary))
        (fields b #:against other #:called other-name)
        (when (book-live? b) (line-for "Add a field: a name, or Deposit = Total / 2, or Late if Due is before 2027-03-18" "New field" (lambda (t) (make-field! b (signal-peek (book-table b)) t)))))
      (related b))))

(part (wrong-line words) (text (or words "") #:foreground 'error #:wrap? #t #:live 'polite #:visible? (and words #t)))       ; words, or #f
;; A line that makes something out of what is typed when Return is pressed. make! answers an off-because when it can't.
(part (line-for placeholder name make!)
  (state typed "")
  (state wrong #f)
  (column #:gap 4
    (text-field typed #:name name #:placeholder placeholder #:problem wrong
                #:on-change (lambda (t) (set! typed t) (set! wrong #f))
                #:on-enter (lambda (t) (define r (make! t)) (if (off-because? r) (set! wrong (off-because-why r)) (begin (set! wrong #f) (set! typed "")))))
    (wrong-line wrong)))

;; ---- the fields -------------------------------------------------------------------------------------

(struct held (id left))          ; the name of a field that is being dragged, and where in its box the pointer is

;; Made again when a field comes, goes or holds something else; its box follows all other changes
(part (fields b #:find? [find? #f] #:against [other #f] #:called [other-name #f])
  (state parts #:from (book-parts b))
  (derived shape (sort (for/list ([p (in-list parts)]) (list (part-id p) (field-type (part-field p)) (field-to (part-field p)))) string<? #:key car))
  (define (board ids)
    (define places (map part-id (snapshot parts)))
    (define boxes (for/hash ([id (in-list ids)]) (values id (if find? (wanted-box b id) (box b id other other-name)))))
    ;; the line of the form that a point is on: rows are as high as what is in them, so the boxes tell
    (define (row-at y)
      (define spans (for/list ([p (in-list parts)]) (define r (element-bounds (hash-ref boxes (part-id p)))) (cons (part-row p) (+ (rect-y r) (rect-h r) (/ gap 2)))))
      (define on (filter (lambda (s) (< y (cdr s))) spans))
      (if (null? on) (add1 (apply max (map car spans))) (apply min (map car on))))
    (define (column-at x) (inexact->exact (round (/ x (/ (+ (rect-w (element-bounds it)) gap) grid-columns)))))
    (define it
      (grid #:name "Fields" #:columns columns #:rows (rows-to-fill parts) #:column-gap gap #:row-gap gap
            #:drop (and (book-live? b) (not find?)
                        (drop-target #:over (lambda (e) (and (held? (drag-data-value (drop-event-data e))) 'move))
                                     #:on-drop (lambda (e _) (define h (drag-data-value (drop-event-data e)))
                                                 (move-box! b (held-id h) (row-at (drop-event-y e)) (column-at (- (drop-event-x e) (held-left h)))))))
        (for/list ([id (in-list (sort ids < #:key (lambda (id) (or (index-of places id) 0))))]) (hash-ref boxes id))))
    it)
  (column (let ([known shape]) (board (map car known)))))
(define (rows-to-fill ps)
  (define n (for/fold ([n 1]) ([p (in-list ps)]) (max n (+ (part-row p) (part-lines p)))))
  (define single (for/hash ([p (in-list ps)] #:when (= 1 (part-lines p))) (values (part-row p) #t)))
  (define run-through (for*/hash ([p (in-list ps)] [i (in-range (part-lines p))]) (values (+ i (part-row p)) #t)))
  (for/list ([i (in-range n)]) (if (or (hash-ref single i #f) (not (hash-ref run-through i #f))) auto (px line-height))))

;; A field's place on the form, and the last one while the field is being taken away
(define (place-of id)
  (define last-one #f)
  (lambda (parts) (define p (findf (lambda (p) (equal? id (part-id p))) parts)) (when p (set! last-one p)) last-one))

(part (find-page b) (scroll-area #:grow 1 (column #:padding 20 (card #:padding 20 (fields b #:find? #t)))))
;; The same box on an empty form: what is typed in it is looked for
(part (wanted-box b id)
  (state parts #:from (book-parts b))
  (state wanted #:from (book-wanted b))
  (define place (snapshot (place-of id)))
  (derived p (place parts))
  (derived f (part-field p))
  (column #:key id #:gap 3 #:grid-row (part-row p) #:grid-column (part-column p) #:column-span (part-width p) #:row-span (part-lines p)
    (text (field-label f) #:font 'caption #:style-class 'secondary #:height 18)
    (text-field (hash-ref wanted (field-id f) "") #:name (field-label f) #:placeholder "Anything"
                #:on-change (lambda (t) (set! wanted (hash-set wanted (field-id f) t))) #:on-enter (lambda (_) (leave-mode! b)))))

(part (box b id other other-name)
  (state parts #:from (book-parts b))
  (state chosen #:from (book-part b))
  (define place (snapshot (place-of id)))
  (derived p (place parts))
  (derived f (part-field p))
  (derived label (field-label f))
  (derived chosen? (equal? chosen id))
  (define ((step! rows columns)) (move-box! b id (+ (part-row p) rows) (+ (part-column p) columns)))
  (define ((grow! by)) (size-box! b id (+ (part-width p) by) (part-lines p)))
  (column #:key id #:gap 3 #:grid-row (part-row p) #:grid-column (part-column p) #:column-span (part-width p) #:row-span (part-lines p)
    (if (book-live? b)
        (button #:align-self 'start #:style-class (if chosen? 'accent 'subtle) #:min-height 18 #:height 18 #:padding-x 4 #:cursor 'grab
                #:name (format "~a: what this field is" label)
                #:tooltip "Press to see or change the field. Drag to move it; the arrow keys move it too."
                #:presents f #:action (lambda () (choose-field! b id))
                #:drag (lambda (x _y) (choose-field! b id) (drag (drag-data #:value (held id x)) #:actions '(move) #:within-window? #t))
                #:keys (hash 'left (step! 0 -1) 'right (step! 0 1) 'up (step! -1 0) 'down (step! 1 0) '(shift left) (grow! -1) '(shift right) (grow! 1))
          (text label #:font 'caption #:foreground (if chosen? 'on-accent 'text-2)))
        (text label #:font 'caption #:style-class 'secondary #:height 18))
    (cond [(worked-out? f) (result-box b id f)]
          [(book-live? b) (value-box b f p)]
          [else (past-box b f p)])
    (when other (otherwise-line b other other-name f))))
;; What the same field of the same record says in the other book, if that is something else
(part (otherwise-line b other name f)
  (state s #:from (book-value b))
  (state its #:from (book-value other))
  (state r #:from (book-current b))
  (derived said
    (let* ([old (and r (store-thing its (thing-id r)))] [g (field-of its (field-id f))] [words (if (and old g) (record-text its old g) "")])
      (and r (not (string=? words (record-text s r f))) (format "~a: ~a" name (if (string=? words "") "empty" words)))))
  (text (or said "") #:font 'caption #:foreground 'caution #:visible? (and said #t)))

;; What a field held is only read. No text in the grid is wrapped, as its columns would then collapse at some widths (rally #731).
(part (past-box b f p)
  (state s #:from (book-value b))
  (state r #:from (book-current b))
  (derived words (let ([t (if r (record-text s r f) "")]) (if (string=? t "") "–" t)))
  (if (equal? "long" (field-type f))
      (text-area words #:name (field-label f) #:read-only? #t #:height (long-height p) #:recognizers (names-known s))
      (text words #:min-height 22)))
;; The name of any record, written in a longer text, is that record: its menu is there, and it says where it is mentioned (below)
(define (names-known s)
  (define names (record-names s))
  (if (hash-empty? names) '() (list (recognizer (sort (hash-keys names) string<?) (lambda (letters) (hash-ref names letters #f)) #:name (lambda (r) (record-title s (thing-id r)))))))
(define (long-height p) (- (* (part-lines p) (+ line-height gap)) gap 21))

;; A field that is worked out: a press shows how. What is missing, or wrong, is said in the box itself.
(part (result-box b id f)
  (state s #:from (book-value b))
  (state r #:from (book-current b))
  (state aim #:from (book-goal b))
  (derived result (and r (store-thing s (thing-id r)) (store-thing s (field-id f)) (record-how s (thing-id r) f)))
  (derived value (if result (how-value result) 'empty))
  (derived words (cond [(not result) ""] [(problem? value) (problem-words value)] [(eq? 'empty value) (or (how-note result) "Nothing yet")] [else (value->words value)]))
  (derived good? (not (or (problem? value) (eq? 'empty value))))
  (derived wanted (and aim r (equal? (goal-record aim) (thing-id r)) (equal? (goal-field aim) (field-id f)) (goal-words aim)))
  (state wrong #f)
  (define (shown) (text words #:foreground (cond [(problem? value) 'error] [(and result (eq? 'empty value)) 'text-2] [else 'text]) #:font (if good? 'body-strong 'body) #:wrap? (book-live? b) #:grow 1))
  (cond
    [(not (book-live? b)) (shown)]
    ;; a number, a date, or nothing yet: a person may type what it should be
    [(and result (or (eq? 'empty value) (rational? value) (date->days value)))
     (row #:gap 6 #:align 'center
       (text "=" #:style-class 'secondary)
       (text-field (or wanted (if good? words "")) #:grow 1 #:name (field-label f) #:placeholder (if (eq? 'empty value) words "") #:problem wrong
                   #:tooltip "Worked out. Type what it should be, and see what would have to change."
                   #:on-change (lambda (t) (set! wrong #f) (choose-field! b id) (aim! b (thing-id r) f t))
                   #:on-enter (lambda (t) (when wanted (define e (reach! b (thing-id r) f t)) (when (off-because? e) (set! wrong (off-because-why e)) (say! b (off-because-why e)))))))]
    [else (button #:center? #f #:align-self 'stretch #:min-width 0 #:name (format "~a, ~a: how it came about" (field-label f) words) #:action (lambda () (choose-field! b id)) (shown))]))

(part (value-box b f p)
  (state s #:from (book-value b))
  (state r #:from (book-current b))
  (derived value (if r (thing-field r (field-key f)) ""))
  (derived words (value-text s f value))
  (derived name (field-label f))
  (derived any? (and r #t))
  (define (put! v #:whole? [whole? #f]) (when r (as-typed b r f (value-text s f v) (lambda () (edit! b (thing-id r) f v #:whole? whole?)))))
  (define (put-whole! v) (put! v #:whole? #t))
  (case (field-type f)
    [("yes-no") (checkbox (if (eq? value #t) "Yes" "No") #:name name #:enabled? any? #:checked? (eq? value #t) #:on-change put-whole!)]
    [("long") (text-area words #:name name #:enabled? any? #:height (long-height p) #:recognizers (names-known s) #:on-change put!)]
    [("choice") (choice (remove-duplicates (append '("") (field-choices f) (if (string? value) (list value) '()))) #:name name #:enabled? any? #:selected value #:align-self 'stretch
                        #:label (lambda (v) (if (equal? v "") "None" v)) #:on-change put-whole!)]
    [("link") (link-box b f value words any?)]
    [("number" "date")
     (text-field value #:name name #:enabled? any? #:placeholder (if (equal? "date" (field-type f)) "Year-month-day" "") #:format (lambda (v) (value-text s f v))
                 #:parse (lambda (t) (define wrong (text-problem f t)) (if wrong (invalid wrong) (text->value s f t)))
                 #:on-change put!)]
    [else (text-field words #:name name #:enabled? any? #:on-change put!)]))

;; A name is typed. One that is there leads to its record; another becomes a new record when Return is pressed or the field is left.
(part (link-box b f value words any?)
  (state s #:from (book-value b))
  (state r #:from (book-current b))
  (state typed #f)                         ; #f, or (cons a record's id what is typed for it)
  (derived to (table-name s (field-to f)))
  (derived titles (sort (map (lambda (r) (record-title s (thing-id r))) (table-records s (field-to f))) string-ci<?))
  (derived name (and typed (string-trim (cdr typed))))
  (derived new? (and name (not (string=? "" name)) (not (findf (lambda (n) (string-ci=? n name)) titles))))
  (define (finish!)
    (define t typed)
    (define of (and t (store-thing (now b) (car t))))
    (when t (set! typed #f))
    (when of (as-typed b of f (cdr t) (lambda () (lead-to! b (car t) f (cdr t))))))
  (column #:gap 3
    (row #:gap 4 #:align 'center
      (combo-box (if (and typed r (equal? (car typed) (thing-id r))) (cdr typed) words) titles
                 #:grow 1 #:name (field-label f) #:enabled? any? #:placeholder (format "A name in ~a" to)
                 #:on-change (lambda (t) (when r (set! typed (cons (thing-id r) t))))
                 #:on-choose (lambda (t) (when r (set! typed (cons (thing-id r) t)) (finish!)))
                 #:on-enter (lambda (_) (finish!)) #:on-leave finish!)
      (icon-button 'arrow-right #:name (format "Go to this ~a" (string-downcase (field-label f))) #:enabled? (and (string? value) (not (string=? value ""))) #:action (lambda () (go-to! b value))))
    (text (if new? (format "New in ~a: Return makes it" to) "") #:font 'caption #:foreground 'accent #:visible? new?)))

;; ---- what leads here --------------------------------------------------------------------------------

;; For each field elsewhere that leads to this record: those records, with some of their fields, and a line to add one
(part (related b)
  (state s #:from (book-value b))
  (state table #:from (book-table b))
  (derived ways (for*/list ([t (in-list (tables s))] [f (in-list (table-fields s (thing-id t)))] #:when (and (equal? "link" (field-type f)) (equal? table (field-to f)))) (cons (thing-id t) (field-id f))))
  (column #:gap 16
    (each ([w ways]) #:key (values w) #:gap 16 (related-card b (car w) (cdr w)))
    (mentioned-card b)))
(part (mentioned-card b)
  (state s #:from (book-value b))
  (state r #:from (book-current b))
  (derived there (if r (mentions s (thing-id r)) '()))
  (card #:padding 20 #:gap 8 #:visible? (pair? there)
    (text (format "Mentioned in (~a)" (length there)) #:font 'body-strong)
    (each ([r there]) #:key (thing-id r) #:gap 6 (record-name b s r))))
;; A record's name, wherever it stands on its own: a press goes there, and its menu has the rest
(define (record-name b s r) (text (text-link (record-title s (thing-id r)) (lambda () (go-to! b (thing-id r)))) #:presents r))

(define shown-fields 3)
;; those that tell most at a glance: results, numbers, lists and days before texts
(define (telling-fields s table way)
  (define (weight f) (case (field-type f) [("formula" "rule") 0] [("number") 1] [("choice") 2] [("date") 3] [("text") 4] [else 9]))
  (define others (filter (lambda (f) (and (not (equal? way (field-id f))) (< (weight f) 9))) (let ([fs (table-fields s table)]) (if (pair? fs) (cdr fs) '()))))
  (define some (take (sort others < #:key weight) (min shown-fields (length others))))
  (filter (lambda (f) (memq f some)) others))
(part (related-card b table way)
  (state s #:from (book-value b))
  (state r #:from (book-current b))
  (derived by (field-of s way))
  (derived there (if (and r by) (filter (lambda (x) (equal? (thing-id r) (thing-field x (field-key by)))) (table-records s table)) '()))
  (derived chosen (telling-fields s table way))
  (define (wide f) (if (member (field-type f) '("text" "choice")) 140 96))
  (define (told r f) (if (and (equal? "formula" (field-type f)) (eq? 'empty (how-value (record-how s (thing-id r) f)))) "–" (record-text s r f)))
  (card #:padding 20 #:gap 8 #:visible? (and r #t)
    (text (format "~a~a (~a)" (table-name s table) (if (and by (equal? table (field-to by))) (format ", by ~a" (field-label by)) "") (length there)) #:font 'body-strong)
    (let ([fs chosen])
      (column #:gap 6
        (when (and (pair? there) (pair? fs))
          (row #:gap 12 (text "" #:grow 1) (for/list ([f (in-list fs)]) (text (field-label f) #:font 'caption #:style-class 'secondary #:width (wide f) #:align 'end))))
        (each ([r there]) #:key (thing-id r) #:gap 6
          (row #:gap 12 #:align 'center
            (row #:grow 1 (record-name b s r))
            (for/list ([f (in-list fs)]) (text (told r f) #:width (wide f) #:align 'end))))))
    (when (book-live? b)
      (line-for (format "Add to ~a: type a name" (string-downcase (table-name s table))) (format "New in ~a" (table-name s table)) (lambda (t) (when (and r by) (add-related! b (thing-id r) by t)) #f)))))

(define (clock-text seconds)
  (define t (seconds->date seconds #f))
  (define (two n) (if (< n 10) (format "0~a" n) n))
  (format "~a ~a, ~a:~a" (date-day t) (vector-ref #("Jan" "Feb" "Mar" "Apr" "May" "Jun" "Jul" "Aug" "Sep" "Oct" "Nov" "Dec") (sub1 (date-month t))) (two (date-hour t)) (two (date-minute t))))
