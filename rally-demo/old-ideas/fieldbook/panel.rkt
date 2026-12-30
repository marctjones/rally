#lang racket/base
;; At the right of a fieldbook's window: what the chosen field is and how its result came about, what was done and by whom, and what is
;; proposed. While rows are taken in, what would come of them.
(require racket/contract/base racket/list racket/string
         (except-in "../../../rally/main.rkt" step-number) "../../../rally-kit/card.rkt" "../../../rally-kit/segmented.rkt" "../../../rally-kit/badge.rkt"
         "../base/store.rkt" "../base/formula.rkt" "../records/model.rkt" "../records/desk.rkt" (only-in "../records/window.rkt" clock-text) (only-in "../records/two-copies.rkt" disagreements)
         "making.rkt" "changes.rkt" "importing.rkt" "book.rkt")
(provide (contract-out [side-panel (-> book? action? element?)] [reasons-view (-> how? string? (-> string? any) element?)] [import-view (-> book? element?)]))

(define (quiet t) (text t #:style-class 'secondary #:wrap? #t))
(define (part title . more) (column #:gap 8 #:align 'stretch (and title (text title #:font 'body-strong)) more))
(define (labelled name control) (column #:gap 4 #:align 'stretch (text name #:font 'caption #:style-class 'secondary) control))

(define (side-panel b ask-assistant)
  (define pages '(field history proposed))
  (define d (book-desk b))
  (column #:width 340 #:align 'stretch
    (row #:padding 10 #:align 'center
         (segmented pages #:name "Beside the record" #:label (lambda (p) (case p [(field) "Field"] [(history) "History"] [else "Proposals"])) #:selected (book-panel b) #:on-change (lambda (p) (signal-set! (book-panel b) p)))
         (row #:grow 1)
         (badge (signal-map length (book-proposed b)) #:visible? (signal-map pair? (book-proposed b))))
    (signal-view (book-panel b) #:grow 1 #:align-self 'stretch
      (lambda (p)
        (scroll-area #:grow 1
          (column #:padding 16 #:gap 22 #:align 'stretch
            (case p [(field) (signal-view (book-then b) #:align-self 'stretch (lambda (t) (if t (quiet "This is the past. Go back to now to see and change what the fields are.") (field-page b))))] [(history) (list (conflicts d) (steps-page b))] [else (proposals-page b ask-assistant)])))))))
(define (conflicts d) (column #:align 'stretch #:visible? (signal-map pair? (desk-conflicts d)) (disagreements d)))

;; ---- the field --------------------------------------------------------------------------------------

(define (field-page b)
  (define chosen (chosen-field b))
  (define last-one #f)
  (define kept (signal-map (lambda (f) (when f (set! last-one f)) (or f last-one)) chosen))
  (signal-view (signal-map (lambda (f) (and f (list (field-id f) (field-type f) (field-to f)))) chosen) #:align-self 'stretch
    (lambda (f) (if f (one-field b kept (second f)) (quiet "Press the name of a field to see what it is, how a result came about, and what the field held before.")))))

(define (one-field b f type)
  (define d (book-desk b))
  (define (field) (signal-peek f))
  (define first? (equal? (field-id (field)) (field-id (title-field (desk-now d) (signal-peek (desk-table d))))))
  (define formula? (equal? type "formula"))
  (define box (signal-map (lambda (id ps) (or (findf (lambda (p) (equal? id (part-id p))) ps) (first ps))) (desk-part d) (desk-parts d)))
  (column #:gap 22 #:align 'stretch
    (part #f
      (labelled "Name" (text-field (signal-map field-label f) #:name "Name of the field" #:on-change (lambda (t) (set-field-part! d (field) 'label t "Name a Field"))))
      (and formula? (formula-editor b f)))
    (and formula? (how-part b f))
    (part "What it holds"
      (choice (map car types) #:label (lambda (t) (cdr (assoc t types))) #:name "What it holds" #:align-self 'stretch #:selected (signal-map field-type f) #:enabled? (not first?)
              #:on-change (lambda (t) (set-kind! b (field) t (and (equal? t "link") (likely-table (desk-now d) (signal-peek (desk-table d)) (field))))))
      (and (equal? type "link")
           (labelled "Records of" (choice (map thing-id (tables (desk-now d))) #:label (lambda (id) (table-name (desk-now d) id)) #:name "Records of" #:align-self 'stretch #:selected (signal-map field-to f)
                                          #:on-change (lambda (id) (set-kind! b (field) "link" id)))))
      (and (equal? type "choice")
           (labelled "The list, a line for each" (text-area (signal-map (lambda (f) (string-join (field-choices f) "\n")) f) #:name "The list" #:height 84
                                                            #:on-change (lambda (t) (set-field-part! d (field) 'choices (filter (lambda (l) (not (string=? l ""))) (string-split t "\n" #:trim? #f)) "Change a List")))))
      (and (member type '("text" "choice")) (not first?)
           (button "Make It a Table of Its Own" #:align-self 'start #:tooltip "Each name becomes a record, once, and this field leads to it" #:action (lambda () (table-of-field! b (field)))))
      (labelled "Width" (slider #:name "Width" #:min 2 #:max grid-columns #:step 1 #:value (signal-map part-width box)
                                #:on-change (lambda (w) (define p (signal-peek box)) (size-box! d (part-id p) (inexact->exact (round w)) (part-lines p))))))
    (and (not formula?) (before-part b f))
    (and (not first?) (button "Remove This Field" #:align-self 'start #:action (lambda () (drop-field! b (field)))))))
;; The table that has most of the names, or the first that is another one
(define (likely-table s table f)
  (define said (remove-duplicates (map (lambda (r) (record-text s r f)) (table-records s table))))
  (define others (filter (lambda (t) (not (equal? table (thing-id t)))) (tables s)))
  (define (hits t) (count (lambda (n) (record-called s (thing-id t) n)) said))
  (thing-id (if (null? others) (first (tables s)) (argmax hits others))))

;; What can't be read stays in the box, and the formula is as it was until it can be
(define (formula-editor b f)
  (define d (book-desk b))
  (define kept (signal-map (lambda (s f) (formula->text s (field-formula f))) (desk-store d) f))
  (define typed (signal #f))
  (define wrong (signal-map (lambda (t) (define r (and t (parse-formula t))) (and (wrong? r) (wrong-words r))) typed))
  (column #:gap 4 #:align 'stretch
    (labelled "Formula" (text-area (computed (lambda () (or (signal-ref typed) (signal-ref kept)))) #:name "Formula" #:height 64
                                   #:on-change (lambda (t) (cond [(formula? (parse-formula t)) (write-formula! b (signal-peek f) t) (signal-set! typed (if (string=? t (signal-peek kept)) #f t))] [else (signal-set! typed t)]))))
    (text (signal-map (lambda (w) (or w "")) wrong) #:foreground 'error #:wrap? #t #:visible? (signal-map string? wrong))
    (text "+ - * / & < > = and or not, if … then … else …, sum of Price of Parts, Name of Customer, today" #:font 'caption #:style-class 'secondary #:wrap? #t)))

;; ---- how a result came about ------------------------------------------------------------------------

(define (how-part b f)
  (define d (book-desk b))
  (define h (computed (lambda () (define s (signal-ref (desk-store d))) (define r (signal-ref (desk-current d))) (define x (signal-ref f)) (and r x (equal? "formula" (field-type x)) (record-how s (thing-id r) x)))))
  (part "How it came about"
    (signal-view h #:align-self 'stretch (lambda (h) (if h (reasons-view h (field-label (signal-peek f)) (lambda (id) (go-to! d id))) (quiet "No record is chosen."))))))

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
  (define d (book-desk b))
  (define past (computed (lambda () (define s (signal-ref (desk-store d))) (define r (signal-ref (desk-current d))) (define x (signal-ref f)) (if (and r x) (field-past s (thing-id r) x) '()))))
  (part "What it held"
    (signal-view past #:align-self 'stretch
      (lambda (past)
        (if (null? past) (quiet "Nothing yet, in this record.")
            (column #:gap 8 #:align 'stretch
              (for/list ([p (in-list (take past (min 8 (length past))))])
                (define x (first p))
                (row #:gap 8 #:align 'center
                     (column #:grow 1 #:align 'stretch (text (if (string=? "" (second p)) "(empty)" (second p)) #:wrap? #t) (text (format "~a, ~a" (step-author x) (clock-text (step-time x))) #:font 'caption #:style-class 'secondary))
                     (icon-button 'clock #:name (format "See the file as it was with ~a" (second p)) #:action (lambda () (look-back! b x)))))))))))

(define most-steps 40)
(define (steps-page b)
  (define d (book-desk b))
  (define refused (signal #f))
  (define problem (signal-map (lambda (r s) (and r (eq? (car r) s) (cdr r))) refused (desk-store d)))
  (part "What was done"
    (quiet "Press the clock to see the whole file as it was then, or the arrow to take back that step alone.")
    (text (signal-map (lambda (p) (or p "")) problem) #:foreground 'caution #:wrap? #t #:live 'polite #:visible? (signal-map string? problem))
    (signal-view (computed (lambda () (cons (signal-ref (desk-store d)) (signal-ref (book-then b))))) #:align-self 'stretch
      (lambda (now)
        (define s (car now))
        (define seen (and (cdr now) (step-id (cadr now))))
        (define steps (store-steps s))
        (column #:gap 10 #:align 'stretch
          (for/list ([x (in-list (take steps (min most-steps (length steps))))])
            (define about (step-about s x))
            (define standing? (step-standing? s x))
            (row #:gap 6 #:align 'center
                 (column #:grow 1 #:align 'stretch
                   (text (if about (format "~a: ~a" (record-title s about) (step-label x)) (step-label x)) #:wrap? #t #:foreground (cond [(equal? seen (step-id x)) 'accent] [standing? 'text] [else 'text-2]))
                   (text (format "~a, ~a~a" (step-author x) (clock-text (step-time x)) (if standing? "" ", taken back")) #:font 'caption #:style-class 'secondary))
                 (icon-button 'clock #:name (format "See the file after ~a" (step-label x)) #:action (lambda () (look-back! b x)))
                 (icon-button 'arrow-undo #:name (format "Take back ~a" (step-label x)) #:enabled? standing?
                              #:action (lambda () (back-to-now! b) (define wrong (take-back! d x)) (signal-set! refused (and wrong (cons (desk-now d) wrong))))))))))))

;; ---- what is proposed -------------------------------------------------------------------------------

(define (what-it-does before after most)
  (column #:gap 3 #:align 'stretch (for/list ([w (in-list (effects before after most))]) (text w #:font 'caption #:wrap? #t))))
(define (proposals-page b ask)
  (define d (book-desk b))
  (part "Proposed, and not done"
    (quiet "The assistant can read this file and propose. Nothing changes before you say yes, and each yes is one step that can be taken back.")
    (button #:action ask #:align-self 'start)
    (signal-view (computed (lambda () (cons (signal-ref (desk-store d)) (signal-ref (book-proposed b))))) #:align-self 'stretch
      (lambda (now)
        (define s (car now))
        (column #:gap 12 #:align 'stretch
          (for/list ([x (in-list (cdr now))])
            (define after (apply-changes s (suggestion-changes x)))
            (card #:gap 8
              (text (suggestion-title x) #:font 'body-strong #:wrap? #t)
              (text (suggestion-why x) #:wrap? #t #:style-class 'secondary)
              (if (string? after)
                  (text (format "This can't be done any more. ~a" after) #:foreground 'caution #:wrap? #t)
                  (column #:gap 3 #:align 'stretch (text "What it would do" #:font 'caption #:style-class 'secondary) (what-it-does s after 6)))
              (row #:gap 8
                   (button "Do It" #:name (format "Do it: ~a" (suggestion-title x)) #:style-class 'accent #:enabled? (store? after) #:action (lambda () (answer! b x #t)))
                   (button "No" #:name (format "No: ~a" (suggestion-title x)) #:action (lambda () (answer! b x #f)))))))))))

;; ---- rows from elsewhere ----------------------------------------------------------------------------

(define (import-view b)
  (define d (book-desk b))
  (scroll-area #:grow 1
    (signal-view (book-plan b) #:align-self 'stretch
      (lambda (p)
        (cond
          [(not p) (row)]
          [else
           (define s (desk-now d))
           (define kinds (remove "formula" (map car types)))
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
