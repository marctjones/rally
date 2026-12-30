#lang rally
;; At the right of a fieldbook's window: what the chosen field is and how its result came about, what was done and by whom, and what is
;; proposed. While rows are taken in, what would come of them.
(require rally/work rally-kit/card rally-kit/segmented rally-kit/badge
         "../base/things.rkt" "../base/formula.rkt" "../base/past.rkt" (except-in "model.rkt" part) "making.rkt" "importing.rkt" "book.rkt" "backwards.rkt" "commands.rkt" "reasons.rkt" "scripts.rkt" (only-in rally-kit/scripting scripting-panel) (only-in rally-kit/script-maker script-maker) (only-in "worlds.rkt" totals)
         (only-in "page.rkt" clock-text line-for wrong-line))
(provide side-panel differences-panel reasons-view import-view)

(define (quiet t) (text t #:style-class 'secondary #:wrap? #t))
(define (small t) (text t #:font 'caption #:style-class 'secondary #:wrap? #t))
(part (heading title) (text title #:font 'body-strong #:wrap? #t))
(define-syntax-rule (section shown ...) (column #:gap 8 shown ...))
(define (labelled name control) (column #:gap 4 (text name #:font 'caption #:style-class 'secondary) control))
(define (or-dash t) (if (string=? t "") "–" t))
(define (plural n) (if (= n 1) "" "s"))

;; try: does something in a what-if of that name, made for it. windows: gives those over which a question is asked
(part (side-panel b ask-assistant #:try [try #f] #:windows [windows (lambda () '())])
  (state panel #:from (book-panel b))
  (state proposed #:from (book-proposed b))
  (state then #:from (book-then b))
  (column #:width 340 #:grow 1
    (row #:padding 10 #:align 'center
      (segmented '(field history proposed scripts) #:name "Beside the record" #:label (lambda (p) (case p [(field) "Field"] [(history) "History"] [(proposed) "Proposals"] [else "Scripts"])) #:selected panel)
      (row #:grow 1)
      (badge (length proposed) #:visible? (pair? proposed)))
    (when (eq? panel 'scripts) (scripts-page b windows))
    (scroll-area #:grow 1 #:key panel #:visible? (not (eq? panel 'scripts))
      (column #:padding 16 #:gap 22
        (case panel
          [(field) (if then (quiet "This is the past. Go back to now to see and change what the fields are.") (field-page b try))]
          [(history) (steps-page b)]
          [(proposed) (proposals-page b ask-assistant)]
          [else (column)])))))

;; ---- scripts ----------------------------------------------------------------------------------------

;; Those in the file, and below them where one is made: of the steps that were done, or written at the prompt
(part (scripts-page b windows)
  (state scripts #:from (saved-scripts b))
  (state how 'steps)
  (column #:grow 1
    (column #:padding 16 #:gap 10 #:visible? (pair? scripts)
      (heading "Scripts in this file")
      (each ([p scripts]) #:key (thing-id (car p)) #:gap 6
        (row #:gap 8 #:align 'center #:presents (car p)
          (text (thing-field (car p) 'name) #:grow 1 #:wrap? #t)
          (if (cdr p) (button "Run" #:name (format "Run ~a" (thing-field (car p) 'name)) #:action (cdr p)) (quiet "It can't be read")))))
    (row #:padding 10 (segmented '(steps prompt) #:name "Make a script" #:label (lambda (h) (if (eq? h 'steps) "From what was done" "Written")) #:selected how #:on-change (lambda (h) (set! how h))))
    (if (eq? how 'steps)
        ;; the control turns the list round, and what was done last is to be at the top
        (grid #:grow 1 #:key 'steps #:padding 16 #:columns (list (fr 1)) #:rows (list (fr 1))
          (snapshot (script-maker (signal-map reverse (steps-to-pick b)) (commands-of b) #:on-make (lambda (s) (keep-script! b s)))))
        (grid #:grow 1 #:key 'prompt #:columns (list (fr 1)) #:rows (list (fr 1)) (scripting-panel (book-scripting b windows))))))      ; neither takes #:grow

;; ---- the field --------------------------------------------------------------------------------------

(part (field-page b try)
  (state chosen #:from (chosen-field b))
  (define last-one #f)
  (derived f (begin (when chosen (set! last-one chosen)) last-one))         ; the last one while it is being taken away
  (derived what (and chosen (list (field-id chosen) (field-type chosen) (field-to chosen))))
  (column (let ([w what])                                                   ; another field, or one that holds something else, is another view
            (if w (one-field b f (second w) try) (quiet "Press the name of a field to see what it is, how a result came about, and what the field held before.")))))

(part (one-field b f type try)
  (state s #:from (book-value b))
  (state parts #:from (book-parts b))
  (state chosen #:from (book-part b))
  (state table #:from (book-table b))
  (define first? (snapshot (equal? (field-id f) (field-id (title-field s table)))))
  (define formula? (snapshot (equal? type "formula")))
  (define rule? (snapshot (equal? type "rule")))
  (define typed? (not (or formula? rule?)))
  (derived box (or (findf (lambda (p) (equal? chosen (part-id p))) parts) (first parts)))
  (column #:gap 22
    (section
      (labelled "Name" (text-field (field-label f) #:name "Name of the field" #:on-change (lambda (t) (set-field-part! b f 'label t "Name a Field"))))
      (when formula? (formula-editor b f))
      (when rule? (rule-editor b f)))
    (when rule? (why-part b f))
    (when rule? (remedies-part b f try))
    (when formula? (ways-part b))
    (when formula? (how-part b f))
    (when formula? (always-part b f))
    (when typed? (all-part b f))
    (section (heading "What it holds")
      (choice (map car types) #:label (lambda (t) (cdr (assoc t types))) #:name "What it holds" #:align-self 'stretch #:selected (field-type f) #:enabled? (not first?)
              #:on-change (lambda (t) (set-kind! b f t (and (equal? t "link") (likely-table s table f)))))
      (when (equal? type "link")
        (labelled "Records of" (choice (map thing-id (tables s)) #:label (lambda (id) (table-name s id)) #:name "Records of" #:align-self 'stretch #:selected (field-to f) #:on-change (lambda (id) (set-kind! b f "link" id)))))
      (when (equal? type "choice")
        (labelled "The list, a line for each"
          (text-area (string-join (field-choices f) "\n") #:name "The list" #:height 84
                     #:on-change (lambda (t) (set-field-part! b f 'choices (filter (lambda (l) (not (string=? l ""))) (string-split t "\n" #:trim? #f)) "Change a List")))))
      (when (and (member type '("text" "choice")) (not first?))
        (button "Make It a Table of Its Own" #:align-self 'start #:tooltip "Each name becomes a record, once, and this field leads to it" #:action (lambda () (table-of-field! b f))))
      (labelled "Width" (slider #:name "Width" #:min 2 #:max grid-columns #:step 1 #:value (part-width box) #:on-change (lambda (w) (size-box! b (part-id box) (inexact->exact (round w)) (part-lines box))))))
    (when typed? (before-part b f))
    (unless first? (button "Remove This Field" #:align-self 'start #:action (lambda () (drop-field! b f))))))
;; The table that has most of the names, or the first that is another one
(define (likely-table s table f)
  (define said (remove-duplicates (map (lambda (r) (record-text s r f)) (table-records s table))))
  (define others (filter (lambda (t) (not (equal? table (thing-id t)))) (tables s)))
  (define (hits t) (count (lambda (n) (record-called s (thing-id t) n)) said))
  (thing-id (if (null? others) (first (tables s)) (argmax hits others))))


;; What can't be read stays in the box, and the formula is as it was until it can be
(part (formula-editor b f)
  (state s #:from (book-value b))
  (derived kept (formula->text s (field-formula f)))
  (state typed #f)
  (derived wrong (let ([r (and typed (parse-formula typed))]) (and (wrong? r) (wrong-words r))))
  (column #:gap 4
    (labelled "Formula" (text-area (or typed kept) #:name "Formula" #:height 64
                                   #:on-change (lambda (t) (cond [(formula? (parse-formula t)) (write-formula! b f t) (set! typed (if (string=? t kept) #f t))] [else (set! typed t)]))))
    (text (or wrong "") #:foreground 'error #:wrap? #t #:visible? (and wrong #t))
    (small "+ - * / & < > = and or not, if … then … else …, sum of Price of Parts, Name of Customer, today")))

;; ---- a yes or no by rules ---------------------------------------------------------------------------

(part (rule-editor b f)
  (state s #:from (book-value b))
  (derived kept (rule->text s (field-formula f)))
  (state typed #f)
  (derived wrong (if typed (rule-wrong s (store-value s (field-id f) 'table) (field-label f) typed) (rule-problem s f)))
  ;; it is taken over when the field is left or the button is pressed: half a rule may be a rule already, and another one
  (define (finish!) (when (and typed (not (off-because? (write-rule! b f typed)))) (set! typed #f)))
  (column #:gap 6
    (labelled "It is so if" (text-area (or typed kept) #:name "Rule" #:height 96 #:on-change (lambda (t) (set! typed (if (string=? t kept) #f t)))))
    (wrong-line wrong)
    (row #:gap 8 #:visible? (and typed #t)
      (button "Use This Rule" #:style-class 'accent #:enabled? (if wrong (off-because wrong) #t) #:action finish!)
      (button "Leave It as It Was" #:action (lambda () (set! typed #f))))
    (small "Join with and, or a new line for another way. Such as: Due is before 2027-03-18, Hours is over 3, Customer is Pays first, any Repairs is Urgent, no Repairs is Paid, not On hold. Repairs are those that lead to this record.")))

;; What is asked: a rule of the record that is seen
(define (asked s r f) (and r (equal? "rule" (field-type f)) (field-of s (field-id f)) (list s (thing-id r) f)))
(part (why-part b f)
  (state s #:from (book-value b))
  (state r #:from (book-current b))
  (define (why-of a)
    (cond [(not a) (section (heading "Why") (quiet "No record is chosen."))]
          [(rule-problem (first a) (third a)) => (lambda (w) (section (heading "Why") (quiet w)))]
          [else
           (define w (apply why a))
           (section (heading (format (if (reason-so? w) "Why ~a is ~a" "Why ~a is not ~a") (record-title (first a) (second a)) (field-label (third a))))
             (why-view w (lambda (id) (go-to! b id))))]))
  (column (why-of (asked s r f))))
;; Each condition with whether it holds, and below it what it goes by. What holds has a check mark and what doesn't a cross, each also in words for
;; those who hear it.
(define most-reasons 24)
(define (why-view w go!)
  (define left most-reasons)
  (define (line r deep)
    (set! left (sub1 left))
    (define words (reason-words r))
    (column #:gap 6
      (row #:gap 8 #:align 'start
           (row #:width (* 14 deep))
           (icon (if (reason-so? r) 'checkmark-circle 'dismiss-circle) #:size 16 #:foreground (if (reason-so? r) 'accent 'text-2) #:name (if (reason-so? r) "Yes:" "No:"))
           (column #:grow 1 #:gap 1
             (text (if (reason-about r) (text-link words (lambda () (go! (reason-about r)))) words) #:wrap? #t)
             (and (reason-now r) (text (reason-now r) #:font 'caption #:style-class 'secondary #:wrap? #t))))
      (for/list ([p (in-list (reason-parts r))] #:when (positive? left)) (line p (add1 deep)))))
  (column #:gap 6 (for/list ([p (in-list (reason-parts w))] #:when (positive? left)) (line p 0)) (and (<= left 0) (quiet "and more"))))

(part (remedies-part b f try)
  (state s #:from (book-value b))
  (state r #:from (book-current b))
  (define (remedies-of a)
    (cond
      [(or (not a) (rule-problem (first a) (third a))) (row)]
      [else
       (define-values (s id x) (apply values a))
       (define want? (not (so? s id (field-id x))))
       (define found (remedies s id x want?))
       (define name (format (if want? "~a is ~a" "~a is not ~a") (record-title s id) (field-label x)))
       (section (heading (if want? "What would make it so" "What would make it not so"))
         (if (null? found) (quiet (if want? "Nothing that a few changes of what was typed could do. Perhaps something new is needed, such as another record." "Nothing that a few changes of what was typed could do."))
             (column #:gap 14
               (for/list ([cs (in-list found)])
                 (define words (changes->words s cs))
                 (column #:gap 6
                   (for/list ([w (in-list words)] [i (in-naturals)]) (text (if (zero? i) w (format "and ~a" w)) #:wrap? #t))
                   (row #:gap 8
                     (when try (button "See What If" #:name (format "See what if: ~a" (string-join words " and ")) #:tooltip "Opens beside the file, which stays as it is" #:action (lambda () (try name (lambda (other) (settle-by! other id x cs))))))
                     (button "Change It" #:name (format "Change it: ~a" (string-join words " and ")) #:action (lambda () (settle-by! b id x cs)))))))))]))
  (column (remedies-of (asked s r f))))

;; ---- a result that is wanted ------------------------------------------------------------------------

;; What was typed where a result stands: each single change that would lead there. A press does it.
(part (ways-part b)
  (state s #:from (book-value b))
  (state aim #:from (book-goal b))
  (define (ways-of s g)
    (define f (and g (field-of s (goal-field g))))
    (define ways (and f (store-thing s (goal-record g)) (ways-to s (goal-record g) f (goal-words g))))
    (define (name-of w) (string-append (field-label (way-field w)) (if (equal? (way-record w) (goal-record g)) "" (format " of ~a" (record-title s (way-record w))))))
    (define (one w)
      (define x (way-field w))
      (define old (record-text s (store-thing s (way-record w)) x))
      (define after (go-way s w))
      (define new (record-text after (store-thing after (way-record w)) x))
      (row #:gap 10 #:align 'center
        (column #:grow 1 #:gap 1
          (text (name-of w) #:wrap? #t)
          (text (if (string=? old "") new (format "~a, and is ~a now" new old)) #:font 'body-strong #:wrap? #t #:foreground (if (way-refused w) 'text-2 'text))
          (cond [(way-refused w) (quiet (way-refused w))]
                [(not (way-exact? w)) (text (format "Rounded: that gives ~a" (way-gives w)) #:font 'caption #:style-class 'secondary)]))
        (unless (way-refused w) (button "Change It" #:name (format "~a becomes ~a" (name-of w) new) #:action (lambda () (go! b (goal-record g) f w))))))
    (cond [(not ways) (row)]
          [(string? ways) (section (heading "What would have to change") (quiet ways))]
          [else (section (heading (format "~a would be ~a with one of these" (field-label f) (goal-words g)))
                  (if (null? ways) (quiet "No single change gives that.") (column #:gap 12 (map one ways)))
                  (button "Leave It" #:align-self 'start #:action (lambda () (aim! b (goal-record g) f #f))))]))
  (column #:visible? (and aim #t) (ways-of s aim)))
;; Which field gives way when a result is typed and Return is pressed, from now on
(part (always-part b f)
  (state s #:from (book-value b))
  (state r #:from (book-current b))
  (derived fields (if r (for/list ([g (in-list (remove-duplicates (map cdr (inputs-of s (thing-id r) f))))] #:when (member (field-type g) '("number" "date"))) (cons (field-id g) (field-label g))) '()))
  (derived back (store-value s (field-id f) 'back))
  (labelled "When a result is typed and Return pressed, change"
    (choice (cons "" (map car fields)) #:name "What gives way" #:align-self 'stretch #:label (lambda (id) (cond [(assoc id fields) => cdr] [else "Ask me"]))
            #:selected (if (assoc back fields) back "") #:on-change (lambda (id) (set-field-part! b f 'back id "Say What Gives Way")))))
;; One field of all the records that are shown
(part (all-part b f)
  (state found #:from (book-found b))
  (section (heading (format "Change it in all ~a records" (length found)))
    (line-for "A formula, such as Hourly rate * 1.1" "Change it in all records" (lambda (t) (change-all! b (map thing-id found) f t)))))

;; ---- two books beside each other --------------------------------------------------------------------

(define most-cells 60)
;; What the second has otherwise than the first: what each result adds up to, what came and went, and then each value, by record. A press on a
;; name shows that record in both. While a result is wanted in one of them, the ways there are here.
(part (differences-panel file other)
  (state a #:from (book-value file))
  (state b #:from (book-value other))
  (define (pair-row name old new #:strong? [strong? #f])
    (row #:gap 8 #:align 'start (text name #:grow 1 #:wrap? #t) (text old #:width 78 #:align 'end #:style-class 'secondary) (text new #:width 78 #:align 'end #:font (if strong? 'body-strong 'body))))
  (define (head words) (text words #:width 78 #:align 'end #:font 'caption #:style-class 'secondary))
  (define (differences a b)
    (define-values (sums news cells) (values (totals a b) (came-and-went a b) (changed-cells a b)))
    (define n (length cells))
    (if (and (null? news) (null? cells)) (quiet "Nothing differs yet. Change something at the right: a rate, a date, a price, or a field in all records at once.")
        (column #:gap 22
          (when (pair? sums) (section (heading "What it comes to") (row #:gap 8 (text "" #:grow 1) (head "The file") (head "What if")) (for/list ([x (in-list sums)]) (pair-row (first x) (second x) (third x) #:strong? #t))))
          (when (pair? news) (section (heading "What came and went") (for/list ([n (in-list news)]) (text n #:wrap? #t))))
          (when (pair? cells)
            (section (heading (format "~a value~a differ~a" n (plural n) (if (= 1 n) "s" "")))
              (for/list ([g (in-list (group-by cell-record (take cells (min most-cells n))))])
                (define r (store-thing b (cell-record (first g))))
                (column #:gap 3
                  (text (text-link (record-title b (thing-id r)) (lambda () (go-to! other (thing-id r)))) #:wrap? #t #:presents r)
                  (for/list ([c (in-list g)]) (pair-row (field-label (cell-field c)) (or-dash (cell-old c)) (or-dash (cell-new c))))))
              (when (> n most-cells) (quiet (format "and ~a more" (- n most-cells)))))))))
  (column #:width 340
    (scroll-area #:grow 1
      (column #:padding 16 #:gap 22 (ways-part file) (ways-part other) (differences a b)))))

;; ---- how a result came about ------------------------------------------------------------------------

(part (how-part b f)
  (state s #:from (book-value b))
  (state r #:from (book-current b))
  (derived came (and r (equal? "formula" (field-type f)) (field-of s (field-id f)) (record-how s (thing-id r) f)))
  (section (heading "How it came about")
    (if came (reasons-view came (field-label f) (lambda (id) (go-to! b id))) (quiet "No record is chosen."))))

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
    (column #:gap 5
      (row #:gap 10 #:align 'start
           (row #:width (* 14 deep))
           (column #:grow 1 #:gap 1
             (text (if (how-about h) (text-link what (lambda () (go! (how-about h)))) what) #:wrap? #t #:font (if (zero? deep) 'body-strong 'body))
             (and under (text (format "= ~a" under) #:font 'caption #:style-class 'secondary #:wrap? #t))
             (and (how-note h) (text (how-note h) #:font 'caption #:foreground 'caution #:wrap? #t)))
           (text words #:foreground ink #:font (if (zero? deep) 'body-strong 'body) #:align 'end #:wrap? #t #:max-width 130))
      (for/list ([p (in-list inner)] #:when (positive? left)) (line p (how-what p) (add1 deep)))))
  (column (line h name 0) (and (<= left 0) (quiet "and more"))))

;; ---- the past ---------------------------------------------------------------------------------------

(part (before-part b f)
  (state work #:from (book-state b))
  (state r #:from (book-current b))
  (derived past (let ([all (if r (field-past work (thing-id r) f) '())]) (take all (min 8 (length all)))))
  (section (heading "What it held")
    (when (null? past) (quiet "Nothing yet, in this record."))
    (each ([p past]) #:key (moment-id (first p)) #:gap 8
      (row #:gap 8 #:align 'center
        (column #:grow 1 (text (if (string=? "" (second p)) "(empty)" (second p)) #:wrap? #t) (text (who-and-when (first p)) #:font 'caption #:style-class 'secondary))
        (icon-button 'clock #:name (format "See the file as it was with ~a" (second p)) #:action (lambda () (look-back! b (first p))))))))
(define (who-and-when m) (format "~a, ~a" (moment-author m) (clock-text (moment-time m))))

(define most-steps 40)
(define (step-words m)
  (define about (moment-about m))
  (define name (if about (record-title (moment-value m) about) ""))
  (string-append (if (pair? (moment-undoes m)) "Taken back: " "") (if (or (string=? name "") (string-prefix? (moment-label m) name)) "" (string-append name ": ")) (moment-label m)))
(part (steps-page b)
  (state work #:from (book-state b))
  (state then #:from (book-then b))
  (state refused #f)                       ; (cons the work at that time, why)
  (derived problem (and refused (eq? (car refused) work) (cdr refused)))
  (derived past (let ([all (work-past work)]) (take all (min most-steps (length all)))))
  (derived seen (and then (moment-id (car then))))
  (section (heading "What was done")
    (quiet "Press the clock to see the whole file as it was then, or the arrow to take back that step alone.")
    (text (or problem "") #:foreground 'caution #:wrap? #t #:live 'polite #:visible? (and problem #t))
    (each ([m past]) #:key (moment-id m) #:gap 10
      (row #:gap 6 #:align 'center #:presents m
        (column #:grow 1
          (text (step-words m) #:wrap? #t #:foreground (cond [(equal? seen (moment-id m)) 'accent] [(moment-stands? m) 'text] [else 'text-2]))
          ;; Work keeps neither who took a step back nor when: the two are those of the step itself
          (text (if (pair? (moment-undoes m)) "Who took it back is not kept" (who-and-when m)) #:font 'caption #:style-class 'secondary))
        (icon-button 'clock #:name (format "See the file after ~a" (moment-label m)) #:action (lambda () (look-back! b m)))
        (icon-button 'arrow-undo #:name (format "Take back ~a" (moment-label m)) #:enabled? (moment-stands? m)
                     #:action (lambda () (define r (take-back! b m)) (set! refused (and (off-because? r) (cons work (off-because-why r))))))))))

;; ---- what is proposed -------------------------------------------------------------------------------

(define (what-it-does before after most)
  (column #:gap 3 (for/list ([w (in-list (effects before after most))]) (text w #:font 'caption #:wrap? #t))))
(part (proposals-page b ask)
  (state s #:from (book-value b))
  (state questions #:from (book-questions b))
  (state proposed #:from (book-proposed b))
  (section (heading "Proposed, and not done")
    (quiet "The assistant can read this file and propose. Nothing changes before you say yes, and each yes is one step that can be taken back.")
    (button #:action ask #:align-self 'start)
    (each ([q (filter (lambda (q) (not (question-answer q))) questions)]) #:key (values q) #:gap 12
      (card #:gap 8 (text (format "~a asks" (question-author q)) #:font 'caption #:style-class 'secondary) (text (question-words q) #:wrap? #t)
        (line-for "Your answer" (format "Answer: ~a" (question-words q)) (lambda (t) (reply! b q t)))))
    (each ([x proposed]) #:key (values x) #:gap 12 (proposed-card b s x))))
(part (proposed-card b s x)
  (derived after ((proposal-change x) s))
  (card #:gap 8 #:presents x
    (text (proposal-title x) #:font 'body-strong #:wrap? #t)
    (text (proposal-why x) #:wrap? #t #:style-class 'secondary)
    (if (string? after)
        (text (format "This can't be done any more. ~a" after) #:foreground 'caution #:wrap? #t)
        (column #:gap 3 (text "What it would do" #:font 'caption #:style-class 'secondary) (what-it-does s after 6)))
    (row #:gap 8
      (button "Do It" #:name (format "Do it: ~a" (proposal-title x)) #:style-class 'accent #:enabled? (things? after) #:action (lambda () (answer! b x #t)))
      (button "No" #:name (format "No: ~a" (proposal-title x)) #:action (lambda () (answer! b x #f))))))

;; ---- rows from elsewhere ----------------------------------------------------------------------------

(part (import-view b)
  (state s #:from (book-value b))
  (state rows-to-take #:from (book-plan b))
  (define kinds (remove* '("formula" "rule") (map car types)))
  (define (column-row p c i)
    (define filled (filter (lambda (v) (not (string=? v ""))) (map (lambda (r) (list-ref r i)) (plan-rows p))))
    (row #:gap 12 #:align 'center
      (text (incoming-label c) #:font 'body-strong #:width 130)
      (if (incoming-field c)
          (text (if (incoming-to c) (format "Leads to ~a" (table-name s (incoming-to c))) (cdr (assoc (incoming-kind c) types))) #:width 170 #:style-class 'secondary)
          (row #:width 170
            (choice kinds #:grow 1 #:label (lambda (k) (format "New: ~a" (string-downcase (cdr (assoc k types))))) #:name (format "What ~a holds" (incoming-label c)) #:selected (incoming-kind c)
                    #:enabled? (not (and (zero? i) (not (plan-table p)))) #:on-change (lambda (k) (set-incoming-kind! b i k)))))
      (text (string-join (take filled (min 3 (length filled))) "  ·  ") #:grow 1)))
  (define (what-comes p)
    (column #:padding 20
      (card #:padding 20 #:gap 14
        (text (format (if (plan-table p) "~a rows for ~a" "~a rows as a new table, ~a") (length (plan-rows p)) (plan-name p)) #:style-class 'title #:wrap? #t)
        (quiet "Nothing is in the file yet. Each line is a column of the rows: what it goes into, and what is in the first of them.")
        (column #:gap 8 (for/list ([c (in-list (plan-columns p))] [i (in-naturals)]) (column-row p c i)))
        (column #:gap 4 (text "What it would do" #:font 'body-strong) (what-it-does s (run-import s p) 12))
        (row #:gap 8 (button "Take Them In" #:style-class 'accent #:action (lambda () (finish-import! b))) (button "Leave It" #:action (lambda () (set! rows-to-take #f)))))))
  (scroll-area #:grow 1 (column (let ([p rows-to-take]) (and p (what-comes p))))))
