#lang racket/base
;; At the right of a fieldbook's window: what the chosen field is and how its result came about, what was done and by whom, and what is
;; proposed. While rows are taken in, what would come of them.
(require racket/contract/base racket/list racket/string
         (except-in "../../../rally/main.rkt" step-number) "../../../rally-kit/card.rkt" "../../../rally-kit/segmented.rkt" "../../../rally-kit/badge.rkt"
         "../../../rally/work.rkt" "../base/things.rkt" "../base/formula.rkt" "../base/past.rkt" "model.rkt" "making.rkt" "importing.rkt" "book.rkt" "backwards.rkt" "commands.rkt" "reasons.rkt" (only-in "worlds.rkt" totals) (only-in "page.rkt" clock-text line-for))
(provide (contract-out [side-panel (->* (book? action?) (#:try (or/c #f (-> string? (-> book? any) any))) element?)] [differences-panel (-> book? book? element?)] [reasons-view (-> how? string? (-> string? any) element?)] [import-view (-> book? element?)]))

(define (quiet t) (text t #:style-class 'secondary #:wrap? #t))
(define (part title . more) (column #:gap 8 #:align 'stretch (and title (text title #:font 'body-strong #:wrap? #t)) more))
(define (labelled name control) (column #:gap 4 #:align 'stretch (text name #:font 'caption #:style-class 'secondary) control))

;; try: does something in a what-if of that name, made for it
(define (side-panel b ask-assistant #:try [try #f])
  (define pages '(field history proposed))
  (column #:width 340 #:align 'stretch
    (row #:padding 10 #:align 'center
         (segmented pages #:name "Beside the record" #:label (lambda (p) (case p [(field) "Field"] [(history) "History"] [else "Proposals"])) #:selected (book-panel b) #:on-change (lambda (p) (signal-set! (book-panel b) p)))
         (row #:grow 1)
         (badge (signal-map length (book-proposed b)) #:visible? (signal-map pair? (book-proposed b))))
    (signal-view (book-panel b) #:grow 1 #:align-self 'stretch
      (lambda (p)
        (scroll-area #:grow 1
          (column #:padding 16 #:gap 22 #:align 'stretch
            (case p [(field) (signal-view (book-then b) #:align-self 'stretch (lambda (t) (if t (quiet "This is the past. Go back to now to see and change what the fields are.") (field-page b try))))] [(history) (steps-page b)] [else (proposals-page b ask-assistant)])))))))

;; ---- the field --------------------------------------------------------------------------------------

(define (field-page b try)
  (define chosen (chosen-field b))
  (define last-one #f)
  (define kept (signal-map (lambda (f) (when f (set! last-one f)) (or f last-one)) chosen))
  (signal-view (signal-map (lambda (f) (and f (list (field-id f) (field-type f) (field-to f)))) chosen) #:align-self 'stretch
    (lambda (f) (if f (one-field b kept (second f) try) (quiet "Press the name of a field to see what it is, how a result came about, and what the field held before.")))))

(define (one-field b f type try)
  (define (field) (signal-peek f))
  (define first? (equal? (field-id (field)) (field-id (title-field (now b) (signal-peek (book-table b))))))
  (define formula? (equal? type "formula"))
  (define rule? (equal? type "rule"))
  (define typed? (not (or formula? rule?)))
  (define box (signal-map (lambda (id ps) (or (findf (lambda (p) (equal? id (part-id p))) ps) (first ps))) (book-part b) (book-parts b)))
  (column #:gap 22 #:align 'stretch
    (part #f
      (labelled "Name" (text-field (signal-map field-label f) #:name "Name of the field" #:on-change (lambda (t) (set-field-part! b (field) 'label t "Name a Field"))))
      (and formula? (formula-editor b f))
      (and rule? (rule-editor b f)))
    (and rule? (why-part b f))
    (and rule? (remedies-part b f try))
    (and formula? (ways-part b))
    (and formula? (how-part b f))
    (and formula? (always-part b f))
    (and typed? (all-part b f))
    (part "What it holds"
      (choice (map car types) #:label (lambda (t) (cdr (assoc t types))) #:name "What it holds" #:align-self 'stretch #:selected (signal-map field-type f) #:enabled? (not first?)
              #:on-change (lambda (t) (set-kind! b (field) t (and (equal? t "link") (likely-table (now b) (signal-peek (book-table b)) (field))))))
      (and (equal? type "link")
           (labelled "Records of" (choice (map thing-id (tables (now b))) #:label (lambda (id) (table-name (now b) id)) #:name "Records of" #:align-self 'stretch #:selected (signal-map field-to f)
                                          #:on-change (lambda (id) (set-kind! b (field) "link" id)))))
      (and (equal? type "choice")
           (labelled "The list, a line for each" (text-area (signal-map (lambda (f) (string-join (field-choices f) "\n")) f) #:name "The list" #:height 84
                                                            #:on-change (lambda (t) (set-field-part! b (field) 'choices (filter (lambda (l) (not (string=? l ""))) (string-split t "\n" #:trim? #f)) "Change a List")))))
      (and (member type '("text" "choice")) (not first?)
           (button "Make It a Table of Its Own" #:align-self 'start #:tooltip "Each name becomes a record, once, and this field leads to it" #:action (lambda () (table-of-field! b (field)))))
      (labelled "Width" (slider #:name "Width" #:min 2 #:max grid-columns #:step 1 #:value (signal-map part-width box)
                                #:on-change (lambda (w) (define p (signal-peek box)) (size-box! b (part-id p) (inexact->exact (round w)) (part-lines p))))))
    (and typed? (before-part b f))
    (and (not first?) (button "Remove This Field" #:align-self 'start #:action (lambda () (drop-field! b (field)))))))
;; The table that has most of the names, or the first that is another one
(define (likely-table s table f)
  (define said (remove-duplicates (map (lambda (r) (record-text s r f)) (table-records s table))))
  (define others (filter (lambda (t) (not (equal? table (thing-id t)))) (tables s)))
  (define (hits t) (count (lambda (n) (record-called s (thing-id t) n)) said))
  (thing-id (if (null? others) (first (tables s)) (argmax hits others))))

;; What can't be read stays in the box, and the formula is as it was until it can be
(define (formula-editor b f)
  (define kept (signal-map (lambda (s f) (formula->text s (field-formula f))) (book-value b) f))
  (define typed (signal #f))
  (define wrong (signal-map (lambda (t) (define r (and t (parse-formula t))) (and (wrong? r) (wrong-words r))) typed))
  (column #:gap 4 #:align 'stretch
    (labelled "Formula" (text-area (computed (lambda () (or (signal-ref typed) (signal-ref kept)))) #:name "Formula" #:height 64
                                   #:on-change (lambda (t) (cond [(formula? (parse-formula t)) (write-formula! b (signal-peek f) t) (signal-set! typed (if (string=? t (signal-peek kept)) #f t))] [else (signal-set! typed t)]))))
    (text (signal-map (lambda (w) (or w "")) wrong) #:foreground 'error #:wrap? #t #:visible? (signal-map string? wrong))
    (text "+ - * / & < > = and or not, if … then … else …, sum of Price of Parts, Name of Customer, today" #:font 'caption #:style-class 'secondary #:wrap? #t)))

;; ---- a yes or no by rules ---------------------------------------------------------------------------

(define (rule-editor b f)
  (define kept (signal-map (lambda (s f) (rule->text s (field-formula f))) (book-value b) f))
  (define typed (signal #f))
  (define wrong (computed (lambda () (define t (signal-ref typed)) (define s (signal-ref (book-value b))) (define x (signal-ref f)) (if t (rule-wrong s (store-value s (field-id x) 'table) (field-label x) t) (rule-problem s x)))))
  ;; it is taken over when the field is left or the button is pressed: half a rule may be a rule already, and another one
  (define (finish!) (define t (signal-peek typed)) (when (and t (not (off-because? (write-rule! b (signal-peek f) t)))) (signal-set! typed #f)))
  (column #:gap 6 #:align 'stretch
    (labelled "It is so if" (text-area (computed (lambda () (or (signal-ref typed) (signal-ref kept)))) #:name "Rule" #:height 96 #:on-change (lambda (t) (signal-set! typed (if (string=? t (signal-peek kept)) #f t)))))
    (text (signal-map (lambda (w) (or w "")) wrong) #:foreground 'error #:wrap? #t #:live 'polite #:visible? (signal-map string? wrong))
    (row #:gap 8 #:visible? (signal-map string? typed)
         (button "Use This Rule" #:style-class 'accent #:enabled? (signal-map (lambda (w) (if w (off-because w) #t)) wrong) #:action finish!)
         (button "Leave It as It Was" #:action (lambda () (signal-set! typed #f))))
    (text "Join with and, or a new line for another way. Such as: Due is before 2027-03-18, Hours is over 3, Customer is Pays first, any Repairs is Urgent, no Repairs is Paid, not On hold. Repairs are those that lead to this record." #:font 'caption #:style-class 'secondary #:wrap? #t)))

(define (asked-of b f)
  (computed (lambda () (define s (signal-ref (book-value b))) (define r (signal-ref (book-current b))) (define x (signal-ref f)) (and r (equal? "rule" (field-type x)) (field-of s (field-id x)) (list s (thing-id r) x)))))
(define (why-part b f)
  (define asked (asked-of b f))
  (signal-view asked #:align-self 'stretch
    (lambda (a)
      (cond [(not a) (part "Why" (quiet "No record is chosen."))]
            [(rule-problem (first a) (third a)) => (lambda (w) (part "Why" (quiet w)))]
            [else
             (define w (apply why a))
             (define title (record-title (first a) (second a)))
             (part (format (if (reason-so? w) "Why ~a is ~a" "Why ~a is not ~a") title (field-label (third a)))
               (why-view w (lambda (id) (go-to! b id))))]))))
;; Each condition with whether it holds, and below it what it goes by. What holds has a check mark and what doesn't a cross, each also in words for
;; those who hear it.
(define most-reasons 24)
(define (why-view w go!)
  (define left most-reasons)
  (define (line r deep)
    (set! left (sub1 left))
    (define words (reason-words r))
    (column #:gap 6 #:align 'stretch
      (row #:gap 8 #:align 'start
           (row #:width (* 14 deep))
           (icon (if (reason-so? r) 'checkmark-circle 'dismiss-circle) #:size 16 #:foreground (if (reason-so? r) 'accent 'text-2) #:name (if (reason-so? r) "Yes:" "No:"))
           (column #:grow 1 #:gap 1 #:align 'stretch
             (text (if (reason-about r) (text-link words (lambda () (go! (reason-about r)))) words) #:wrap? #t)
             (and (reason-now r) (text (reason-now r) #:font 'caption #:style-class 'secondary #:wrap? #t))))
      (for/list ([p (in-list (reason-parts r))] #:when (positive? left)) (line p (add1 deep)))))
  (column #:gap 6 #:align 'stretch (for/list ([p (in-list (reason-parts w))] #:when (positive? left)) (line p 0)) (and (<= left 0) (quiet "and more"))))

(define (remedies-part b f try)
  (signal-view (asked-of b f) #:align-self 'stretch
    (lambda (a)
      (cond
        [(or (not a) (rule-problem (first a) (third a))) (row)]
        [else
         (define-values (s id x) (apply values a))
         (define want? (not (so? s id (field-id x))))
         (define found (remedies s id x want?))
         (define name (format (if want? "~a is ~a" "~a is not ~a") (record-title s id) (field-label x)))
         (part (if want? "What would make it so" "What would make it not so")
           (if (null? found) (quiet (if want? "Nothing that a few changes of what was typed could do. Perhaps something new is needed, such as another record." "Nothing that a few changes of what was typed could do."))
               (column #:gap 14 #:align 'stretch
                 (for/list ([cs (in-list found)])
                   (define words (changes->words s cs))
                   (column #:gap 6 #:align 'stretch
                     (for/list ([w (in-list words)] [i (in-naturals)]) (text (if (zero? i) w (format "and ~a" w)) #:wrap? #t))
                     (row #:gap 8
                          (and try (button "See What If" #:name (format "See what if: ~a" (string-join words " and ")) #:tooltip "Opens beside the file, which stays as it is" #:action (lambda () (try name (lambda (other) (settle-by! other id x cs))))))
                          (button "Change It" #:name (format "Change it: ~a" (string-join words " and ")) #:action (lambda () (settle-by! b id x cs)))))))))]))))

;; ---- a result that is wanted ------------------------------------------------------------------------

;; What was typed where a result stands: each single change that would lead there. A press does it.
(define (ways-part b)
  (define aim (book-goal b))
  (column #:gap 0 #:align 'stretch #:visible? (signal-map goal? aim)
    (signal-view (computed (lambda () (cons (signal-ref (book-value b)) (signal-ref aim)))) #:align-self 'stretch
      (lambda (both)
        (define-values (s g) (values (car both) (cdr both)))
        (define f (and g (field-of s (goal-field g))))
        (define ways (and f (store-thing s (goal-record g)) (ways-to s (goal-record g) f (goal-words g))))
        (define (name-of w) (string-append (field-label (way-field w)) (if (equal? (way-record w) (goal-record g)) "" (format " of ~a" (record-title s (way-record w))))))
        (define (one w)
          (define x (way-field w))
          (define old (record-text s (store-thing s (way-record w)) x))
          (define after (go-way s w))
          (define new (record-text after (store-thing after (way-record w)) x))
          (define words (if (string=? old "") new (format "~a, and is ~a now" new old)))
          (row #:gap 10 #:align 'center
               (column #:grow 1 #:gap 1 #:align 'stretch
                 (text (name-of w) #:wrap? #t)
                 (text words #:font 'body-strong #:wrap? #t #:foreground (if (way-refused w) 'text-2 'text))
                 (cond [(way-refused w) (quiet (way-refused w))]
                       [(way-exact? w) #f]
                       [else (text (format "Rounded: that gives ~a" (way-gives w)) #:font 'caption #:style-class 'secondary)]))
               (and (not (way-refused w)) (button "Change It" #:name (format "~a becomes ~a" (name-of w) new) #:action (lambda () (go! b (goal-record g) f w))))))
        (cond [(not ways) (row)]
              [(string? ways) (part "What would have to change" (quiet ways))]
              [else (part (format "~a would be ~a with one of these" (field-label f) (goal-words g))
                      (if (null? ways) (quiet "No single change gives that.") (column #:gap 12 #:align 'stretch (map one ways)))
                      (button "Leave It" #:align-self 'start #:action (lambda () (aim! b (goal-record g) f #f))))])))))
;; Which field gives way when a result is typed and Return is pressed, from now on
(define (always-part b f)
  (define fields (computed (lambda () (define s (signal-ref (book-value b))) (define r (signal-ref (book-current b)))
                                      (if r (for/list ([g (in-list (remove-duplicates (map cdr (inputs-of s (thing-id r) (signal-ref f)))))] #:when (member (field-type g) '("number" "date"))) (cons (field-id g) (field-label g))) '()))))
  (labelled "When a result is typed and Return pressed, change"
    (signal-view fields #:align-self 'stretch
      (lambda (fs) (choice (cons "" (map car fs)) #:name "What gives way" #:align-self 'stretch #:label (lambda (id) (cond [(assoc id fs) => cdr] [else "Ask me"]))
                           #:selected (signal-map (lambda (s f) (define k (store-value s (field-id f) 'back)) (if (assoc k fs) k "")) (book-value b) f)
                           #:on-change (lambda (id) (set-field-part! b (signal-peek f) 'back id "Say What Gives Way")))))))
;; One field of all the records that are shown
(define (all-part b f)
  (part (signal-map (lambda (rs) (format "Change it in all ~a records" (length rs))) (book-found b))
    (line-for "A formula, such as Hourly rate * 1.1" "Change it in all records" (lambda (t) (change-all! b (map thing-id (signal-peek (book-found b))) (signal-peek f) t)))))

;; ---- two books beside each other --------------------------------------------------------------------

(define most-cells 60)
;; What the second has otherwise than the first: what each result adds up to, what came and went, and then each value, by record. A press on a
;; name shows that record in both. While a result is wanted in one of them, the ways there are here.
(define (differences-panel file other)
  (define both (computed (lambda () (list (signal-ref (book-value file)) (signal-ref (book-value other))))))
  (define (pair-row name old new #:strong? [strong? #f])
    (row #:gap 8 #:align 'start (text name #:grow 1 #:wrap? #t) (text old #:width 78 #:align 'end #:style-class 'secondary) (text new #:width 78 #:align 'end #:font (if strong? 'body-strong 'body))))
  (define heads (row #:gap 8 (text "" #:grow 1) (text "The file" #:width 78 #:align 'end #:font 'caption #:style-class 'secondary) (text "What if" #:width 78 #:align 'end #:font 'caption #:style-class 'secondary)))
  (column #:width 340 #:align 'stretch
    (scroll-area #:grow 1
      (column #:padding 16 #:gap 22 #:align 'stretch
        (ways-part file) (ways-part other)
        (signal-view both #:align-self 'stretch
          (lambda (both)
            (define-values (a b) (apply values both))
            (define sums (totals a b))
            (define news (came-and-went a b))
            (define cells (changed-cells a b))
            (define groups (group-by cell-record (take cells (min most-cells (length cells)))))
            (if (and (null? news) (null? cells)) (quiet "Nothing differs yet. Change something at the right: a rate, a date, a price, or a field in all records at once.")
                (column #:gap 22 #:align 'stretch
                  (and (pair? sums) (part "What it comes to" heads (for/list ([x (in-list sums)]) (pair-row (first x) (second x) (third x) #:strong? #t))))
                  (and (pair? news) (part "What came and went" (for/list ([n (in-list news)]) (text n #:wrap? #t))))
                  (and (pair? cells)
                       (part (format "~a value~a differ~a" (length cells) (if (= 1 (length cells)) "" "s") (if (= 1 (length cells)) "s" ""))
                         (for/list ([g (in-list groups)])
                           (define r (store-thing b (cell-record (first g))))
                           (column #:gap 3 #:align 'stretch
                             (text (text-link (record-title b (thing-id r)) (lambda () (go-to! other (thing-id r)))) #:wrap? #t #:presents r)
                             (for/list ([c (in-list g)]) (pair-row (field-label (cell-field c)) (or-dash (cell-old c)) (or-dash (cell-new c))))))
                         (and (> (length cells) most-cells) (quiet (format "and ~a more" (- (length cells) most-cells))))))))))))))
(define (or-dash t) (if (string=? t "") "–" t))

;; ---- how a result came about ------------------------------------------------------------------------

(define (how-part b f)
  (define h (computed (lambda () (define s (signal-ref (book-value b))) (define r (signal-ref (book-current b))) (define x (signal-ref f)) (and r x (equal? "formula" (field-type x)) (record-how s (thing-id r) x)))))
  (part "How it came about"
    (signal-view h #:align-self 'stretch (lambda (h) (if h (reasons-view h (field-label (signal-peek f)) (lambda (id) (go-to! b id))) (quiet "No record is chosen."))))))

(define most 40)
(define (reasons-view h name go!)
  (define (said v) (cond [(problem? v) (problem-words v)] [(eq? v 'empty) "empty"] [else (value->words v)]))
  ;; what is written in the formula itself needs no reason, and several things are shown one by one
  (define (told parts) (append* (for/list ([p (in-list parts)]) (cond [(list? (how-value p)) (told (how-parts p))] [(and (null? (how-parts p)) (not (how-about p)) (literal? p)) '()] [else (list p)]))))
  (define (literal? p) (or (string=? (how-what p) (said (how-value p))) (regexp-match? #px"^[\"\\d.]" (how-what p)) (member (how-what p) '("yes" "no" "empty"))))
  (define left most)
  (define (line h what deep)
    (set! left (sub1 left))
    (define v (how-value h))
    (define words (said v))
    (define ink (cond [(problem? v) 'error] [(eq? v 'empty) 'caution] [else 'text]))
    (define parts (told (how-parts h)))
    ;; a field that is worked out has its formula as its one part, with the same result: the two are one line
    (define inner (if (and (= 1 (length parts)) (equal? v (how-value (first parts))) (pair? (how-parts (first parts)))) (told (how-parts (first parts))) parts))
    (define under (if (and (= 1 (length parts)) (not (eq? inner parts))) (how-what (first parts)) #f))
    (column #:gap 5 #:align 'stretch
      (row #:gap 10 #:align 'start
           (row #:width (* 14 deep))
           (column #:grow 1 #:gap 1 #:align 'stretch
             (text (if (how-about h) (text-link what (lambda () (go! (how-about h)))) what) #:wrap? #t #:font (if (zero? deep) 'body-strong 'body))
             (and under (text (format "= ~a" under) #:font 'caption #:style-class 'secondary #:wrap? #t))
             (and (how-note h) (text (how-note h) #:font 'caption #:foreground 'caution #:wrap? #t)))
           (text words #:foreground ink #:font (if (zero? deep) 'body-strong 'body) #:align 'end #:wrap? #t #:max-width 130))
      (for/list ([p (in-list inner)] #:when (positive? left)) (line p (how-what p) (add1 deep)))))
  (column #:align 'stretch (line h name 0) (and (<= left 0) (quiet "and more"))))

;; ---- the past ---------------------------------------------------------------------------------------

(define (before-part b f)
  (define past (computed (lambda () (define r (signal-ref (book-current b))) (define x (signal-ref f)) (if (and r x) (field-past (signal-ref (book-state b)) (thing-id r) x) '()))))
  (part "What it held"
    (signal-view past #:align-self 'stretch
      (lambda (past)
        (if (null? past) (quiet "Nothing yet, in this record.")
            (column #:gap 8 #:align 'stretch
              (for/list ([p (in-list (take past (min 8 (length past))))])
                (define x (first p))
                (row #:gap 8 #:align 'center
                     (column #:grow 1 #:align 'stretch (text (if (string=? "" (second p)) "(empty)" (second p)) #:wrap? #t) (text (format "~a, ~a" (moment-author x) (clock-text (moment-time x))) #:font 'caption #:style-class 'secondary))
                     (icon-button 'clock #:name (format "See the file as it was with ~a" (second p)) #:action (lambda () (look-back! b x)))))))))))

(define most-steps 40)
(define (steps-page b)
  (define refused (signal #f))
  (define problem (signal-map (lambda (r w) (and r (eq? (car r) w) (cdr r))) refused (book-state b)))
  (part "What was done"
    (quiet "Press the clock to see the whole file as it was then, or the arrow to take back that step alone.")
    (text (signal-map (lambda (p) (or p "")) problem) #:foreground 'caution #:wrap? #t #:live 'polite #:visible? (signal-map string? problem))
    (signal-view (computed (lambda () (cons (work-past (signal-ref (book-state b))) (signal-ref (book-then b))))) #:align-self 'stretch
      (lambda (both)
        (define past (car both))
        (define seen (and (cdr both) (moment-id (cadr both))))
        (column #:gap 10 #:align 'stretch
          (for/list ([m (in-list (take past (min most-steps (length past))))])
            (define about (moment-about m))
            (define back? (pair? (moment-undoes m)))
            (define label (string-append (if back? "Taken back: " "") (let ([name (if about (record-title (moment-value m) about) "")]) (if (or (string=? name "") (string-prefix? (moment-label m) name)) "" (string-append name ": "))) (moment-label m)))
            (row #:gap 6 #:align 'center #:presents m
                 (column #:grow 1 #:align 'stretch
                   (text label #:wrap? #t #:foreground (cond [(equal? seen (moment-id m)) 'accent] [(moment-stands? m) 'text] [else 'text-2]))
                   ;; Work keeps neither who took a step back nor when: the two are those of the step itself
                   (text (if back? "Who took it back is not kept" (format "~a, ~a" (moment-author m) (clock-text (moment-time m)))) #:font 'caption #:style-class 'secondary))
                 (icon-button 'clock #:name (format "See the file after ~a" (moment-label m)) #:action (lambda () (look-back! b m)))
                 (icon-button 'arrow-undo #:name (format "Take back ~a" (moment-label m)) #:enabled? (moment-stands? m)
                              #:action (lambda () (define r (take-back! b m)) (signal-set! refused (and (off-because? r) (cons (signal-peek (book-state b)) (off-because-why r)))))))))))))

;; ---- what is proposed -------------------------------------------------------------------------------

(define (what-it-does before after most)
  (column #:gap 3 #:align 'stretch (for/list ([w (in-list (effects before after most))]) (text w #:font 'caption #:wrap? #t))))
(define (proposals-page b ask)
  (part "Proposed, and not done"
    (quiet "The assistant can read this file and propose. Nothing changes before you say yes, and each yes is one step that can be taken back.")
    (button #:action ask #:align-self 'start)
    (signal-view (book-questions b) #:align-self 'stretch
      (lambda (qs)
        (column #:gap 12 #:align 'stretch
          (for/list ([q (in-list qs)] #:unless (question-answer q))
            (card #:gap 8 (text (format "~a asks" (question-author q)) #:font 'caption #:style-class 'secondary) (text (question-words q) #:wrap? #t)
                  (line-for "Your answer" (format "Answer: ~a" (question-words q)) (lambda (t) (reply! b q t))))))))
    (signal-view (computed (lambda () (cons (signal-ref (book-value b)) (signal-ref (book-proposed b))))) #:align-self 'stretch
      (lambda (now)
        (define s (car now))
        (column #:gap 12 #:align 'stretch
          (for/list ([x (in-list (cdr now))])
            (define after ((proposal-change x) s))
            (card #:gap 8 #:presents x
              (text (proposal-title x) #:font 'body-strong #:wrap? #t)
              (text (proposal-why x) #:wrap? #t #:style-class 'secondary)
              (if (string? after)
                  (text (format "This can't be done any more. ~a" after) #:foreground 'caution #:wrap? #t)
                  (column #:gap 3 #:align 'stretch (text "What it would do" #:font 'caption #:style-class 'secondary) (what-it-does s after 6)))
              (row #:gap 8
                   (button "Do It" #:name (format "Do it: ~a" (proposal-title x)) #:style-class 'accent #:enabled? (things? after) #:action (lambda () (answer! b x #t)))
                   (button "No" #:name (format "No: ~a" (proposal-title x)) #:action (lambda () (answer! b x #f)))))))))))

;; ---- rows from elsewhere ----------------------------------------------------------------------------

(define (import-view b)
  (scroll-area #:grow 1
    (signal-view (book-plan b) #:align-self 'stretch
      (lambda (p)
        (cond
          [(not p) (row)]
          [else
           (define s (now b))
           (define kinds (remove* '("formula" "rule") (map car types)))
           (define n (length (plan-rows p)))
           (column #:padding 20 #:align 'stretch
             (card #:padding 20 #:gap 14
               (text (format (if (plan-table p) "~a rows for ~a" "~a rows as a new table, ~a") n (plan-name p)) #:style-class 'title #:wrap? #t)
               (quiet "Nothing is in the file yet. Each line is a column of the rows: what it goes into, and what is in the first of them.")
               (column #:gap 8 #:align 'stretch
                 (for/list ([c (in-list (plan-columns p))] [i (in-naturals)])
                   (define some (take (filter (lambda (v) (not (string=? v ""))) (map (lambda (r) (list-ref r i)) (plan-rows p))) (min 3 (count (lambda (r) (not (string=? "" (list-ref r i)))) (plan-rows p)))))
                   (row #:gap 12 #:align 'center
                        (text (incoming-label c) #:font 'body-strong #:width 130)
                        (if (incoming-field c)
                            (text (if (incoming-to c) (format "Leads to ~a" (table-name s (incoming-to c))) (cdr (assoc (incoming-kind c) types))) #:width 170 #:style-class 'secondary)
                            (row #:width 170 (choice kinds #:grow 1 #:label (lambda (k) (format "New: ~a" (string-downcase (cdr (assoc k types))))) #:name (format "What ~a holds" (incoming-label c)) #:selected (incoming-kind c) #:enabled? (not (and (zero? i) (not (plan-table p))))
                                                             #:on-change (lambda (k) (set-incoming-kind! b i k)))))
                        (text (string-join some "  ·  ") #:grow 1))))
               (column #:gap 4 #:align 'stretch (text "What it would do" #:font 'body-strong) (what-it-does s (run-import s p) 12))
               (row #:gap 8 (button "Take Them In" #:style-class 'accent #:action (lambda () (finish-import! b))) (button "Leave It" #:action (lambda () (signal-set! (book-plan b) #f))))))])))))
