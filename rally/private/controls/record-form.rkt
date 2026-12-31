#lang racket/base
;; A form over a record (layer 4; docs/DESIGN.md §8, rally #139): a list of fields, each a label and a part of an immutable
;; value, as a two-column grid of controls. A settings dialog is such a list.
;;
;;   (struct settings (name port wrap?))
;;   (record-form (list (record-field settings name "Name")
;;                      (record-field settings port "Port" (text-entry #:format number->string #:parse ->port))
;;                      (record-field settings wrap? "Wrap lines" (check-entry)))
;;                current #:on-change (lambda (new) (signal-set! current new)))
;;
;; One way: the form shows the record, or a signal of one, and reports the record a change would make. It is a new
;; record each time, and only of right values. What is wrong with a field shows below it, as text-field.rkt says when.
;;
;; Given a declaration (base/record.rkt) in place of the list, the form takes its fields from it: a control for each part by what
;; the part may be, or the declaration's own #:entry, with its help below it. A value that is not right is not reported, whichever
;; control it came from.
;;
;; A field: its label, how to read its part of the record, and how to make the record with another; record-field writes
;; the two for a field of a struct. Its entry makes the control: text-entry, text-area-entry, number-entry, check-entry,
;; choice-entry, or one of an application's own.
(require (only-in "../base/site.rkt" placed) "../base/contract.rkt" "../base/record.rkt" (only-in "../base/words.rkt" word) racket/list (for-syntax racket/base racket/syntax syntax/parse)
         "../tree/element-author.rkt" (only-in "../tree/element.rkt" own-signal!) "../mechanisms/layout.rkt" "../runtime/element-services.rkt" "../tree/signal.rkt" "../elements/text.rkt" "../elements/text-field.rkt"
         "simple.rkt" "choice.rkt" "number-field.rkt" "text-area.rkt" "../paint-kit/base.rkt")
(define report/c (-> any/c any))
(provide
 record-form record-field declared-field
 (contract-out
  [form-field (->* (string? (-> any/c any/c) (-> any/c any/c any/c)) (form-entry? #:key any/c) form-field?)]
  [form-field? (-> any/c boolean?)]
  [struct form-entry ([make (-> signal? string? report/c (-> (or/c #f string?) any) element?)] [label (or/c 'beside 'top 'itself)])]
  [text-entry (->* () (#:format (-> any/c string?) #:parse (-> string? any/c) #:validate (-> any/c (or/c #f string?))
                       #:placeholder string?)
                   form-entry?)]
  [number-entry (->* () (#:min real? #:max real? #:step (and/c rational? positive?) #:decimals exact-nonnegative-integer?) form-entry?)]
  [text-area-entry (->* () (#:lines exact-positive-integer?) form-entry?)]
  [check-entry (-> form-entry?)]
  [choice-entry (->* ((listof any/c)) (#:label (-> any/c string?)) form-entry?)]
  [record-form? (-> any/c boolean?)]
  [record-form-control (-> record-form? any/c (or/c #f element?))]
  [record-form-reset! (-> record-form? any)]
  [record-form-pending (-> record-form? signal?)]
  [record-form-check! (-> record-form? (listof (cons/c string? string?)))]))

;; make: (value-signal label report! problem!) -> the control. report! takes a new value of the field, problem! what is
;; wrong with what is typed, or #f. label: where the form shows it: 'beside the middle of the control, or its first line
;; ('top), or not at all, when the control shows it 'itself, as a checkbox does.
(struct form-entry (make label))
;; problem: a value -> what is wrong with it, or #f. help: #f, or what to know of the field. required?: whether it has to be filled in
(struct field (label get set entry key problem-of help required?))
(define (form-field label get set [entry (text-entry)] #:key [key label]) (field label get set entry key (lambda (v) #f) #f #f))
;; A declared part as a field of what get reads and set makes
(define (declared-field f get set)
  (field (record-part-label f) get set (or (record-part-entry f) (kind-entry (record-part-kind f))) (record-part-key f)
         (lambda (v) (field-problem f v)) (record-part-help f) (must-fill? f)))
(define (declaration-fields d)
  (define make (record-declaration-make d))
  (define (parts r) (rest (vector->list (struct->vector r))))
  (for/list ([f (in-list (record-declaration-fields d))] [i (in-naturals)])
    (declared-field f (lambda (r) (list-ref (parts r) i)) (lambda (r v) (apply make (list-set (parts r) i v))))))
(define form-field? field?)

(define-syntax (record-field stx)
  (syntax-parse stx
    [(_ name:id part:id label:expr (~optional entry:expr))
     #:with get (format-id #'name "~a-~a" #'name #'part)
     #'(form-field label (lambda (r) (get r)) (lambda (r v) (struct-copy name r [part v])) (~? entry) #:key 'part)]))

;; ---- entries --------------------------------------------------------------------------------------

(define (text-entry #:format [format #f] #:parse [parse #f] #:validate [validate #f] #:placeholder [placeholder ""])
  (form-entry (lambda (value label report! problem!)
                (text-field value #:name label #:placeholder placeholder #:format format #:parse parse #:validate validate
                            #:on-change report! #:on-problem problem!))
              'beside))
(define (number-entry #:min [low -inf.0] #:max [high +inf.0] #:step [step 1] #:decimals [decimals 0])
  (form-entry (lambda (value label report! problem!)
                (number-field value #:name label #:min low #:max high #:step step #:decimals decimals
                              #:on-change report! #:on-problem problem!))
              'beside))
(define (text-area-entry #:lines [lines 4])
  (form-entry (lambda (value label report! problem!) (text-area value #:name label #:lines lines #:on-change report!)) 'top))
(define (check-entry)
  (form-entry (lambda (value label report! problem!) (checkbox label #:checked? value #:on-change report!)) 'itself))
;; One of some values, each shown by its label.
(define (choice-entry options #:label [label-of (lambda (v) (format "~a" v))])
  (form-entry (lambda (value label report! problem!)
                (choice options #:label label-of #:name label #:selected value #:on-change report!))
              'beside))

;; The control for a part, by its kind. In a dialog a part may be `unset`, which shows as nothing.
(define (kind-entry k)
  (define ((or-empty write) v) (if (unset? v) "" (write v)))
  (cond [(number-kind? k)
         (define plain (number-entry #:min (number-kind-min k) #:max (number-kind-max k) #:step (number-kind-step k) #:decimals (number-kind-decimals k)))
         (form-entry (lambda (value label report! problem!)
                       ((form-entry-make plain) (signal-map (lambda (v) (if (unset? v) #f v)) value) label report! problem!))
                     'beside)]
        [(boolean-kind? k) (check-entry)]
        [(choice-kind? k) (choice-entry (choice-kind-options k) #:label (choice-kind-label k))]
        [(> (text-kind-lines k) 1) (text-area-entry #:lines (text-kind-lines k))]
        [else (text-entry #:format (or-empty (or (text-kind-format k) values)) #:parse (text-kind-parse k) #:validate (text-kind-validate k)
                          #:placeholder (text-kind-placeholder k))]))

;; ---- the form -------------------------------------------------------------------------------------

;; A field has two rows, the control's and one of a fixed height for what is wrong with it. Were that row to come and
;; go, a press on a button below the form, which leaves the field and so shows its problem, would move the button away before the
;; release, and nothing would be clicked.
(define message-height 20)
(define first-line 6)       ; from a control's top to the text of its first line
(define-control record-form grid-type
  (properties [on-change #f #:contract (or/c #f (takes/c (-> any/c any)))])
  (lambda (opts pass declared record)
    (define fields (if (record-declaration? declared) (declaration-fields declared) declared))
    (unless (and (list? fields) (andmap field? fields)) (placed (raise-argument-error 'record-form "(or/c record-declaration? (listof form-field?))" declared)))
    (define on-change (hash-ref opts '#:on-change))
    (define shown (if (signal? record) record (signal record)))
    (define ((report! f problem!) v)
      (define wrong ((field-problem-of f) v))
      (cond [wrong (problem! wrong)]
            [else (define new ((field-set f) (signal-ref shown) v))
                  (unless (signal? record) (signal-set! shown new))
                  (when on-change (on-change new))]))
    (define controls
      (for/list ([f (in-list fields)])
        (define value (signal-map (field-get f) shown))
        ;; a problem is about the value that was there: when the record gets another, it is over
        (define problem (signal #f))
        (define (problem! m) (signal-set! problem (and m (cons (signal-ref value) m))))
        (define control ((form-entry-make (field-entry f)) value (field-label f) (report! f problem!) problem!))
        (define message
          (signal-map (lambda (p v) (if (and p (equal? (car p) v)) (cdr p) "")) problem value))
        (own-signal! control 'problem problem)
        (when (field-required? f) (for ([c (in-list (pick-described control))]) (set-property! c 'required? #t)))
        (vector f control message (lambda () (define p ((field-problem-of f) (signal-ref value))) (problem! p) p))))
    (define el
      (apply pass grid #:columns (list 'auto (fr 1)) #:rows (if (null? fields) (list 'auto) (append* (for/list ([_ (in-list fields)]) (list 'auto message-height))))
             #:column-gap 10 #:role 'form
             (append*
              (for/list ([c (in-list controls)] [i (in-naturals)])
                (define f (vector-ref c 0)) (define control (vector-ref c 1)) (define message (vector-ref c 2))
                (define (put! el row column) (set-property! el 'grid-row row) (set-property! el 'grid-column column) el)
                (append
                 (case (form-entry-label (field-entry f))
                   [(beside) (list (text (field-label f) #:grid-row (* 2 i) #:grid-column 0 #:align-self 'center))]
                   [(top) (list (column #:grid-row (* 2 i) #:grid-column 0 #:align-self 'start (column #:height first-line) (text (field-label f))))]
                   [else '()])
                 (list (put! control (* 2 i) 1)
                       (text message #:style-class 'error #:live 'polite #:visible? (signal-map (lambda (m) (not (string=? m ""))) message)
                             #:grid-row (add1 (* 2 i)) #:grid-column 1))
                 (cond [(field-help f)
                        (define help
                          (text (field-help f) #:style-class 'secondary #:visible? (signal-map (lambda (m) (string=? m "")) message)
                                #:grid-row (add1 (* 2 i)) #:grid-column 1))
                        (for ([c (in-list (pick-described control))]) (set-property! c 'described-by (list help)))
                        (list help)]
                       [else '()]))))))
    (unless (signal? record) (own-signal! el 'record shown))
    (hash-set! (element-data el) 'form-controls (for/list ([c (in-list controls)]) (cons (vector-ref c 0) (vector-ref c 1))))
    (hash-set! (element-data el) 'form-checks (for/list ([c (in-list controls)]) (vector-ref c 3)))
    el))
;; What the help of a field describes: its text field, or else the control itself
(define (pick-described control)
  (define texts (text-fields control))
  (if (null? texts) (list control) texts))

(define (controls-of el) (hash-ref (element-data el) 'form-controls #f))
(define (record-form? v) (and (element? v) (eq? (element-type v) grid-type) (controls-of v) #t))
(define (record-form-control el key)
  (for/first ([c (in-list (controls-of el))] #:when (equal? (field-key (car c)) key)) (cdr c)))

;; Puts back each field's text for the value it has: for a Clear or Cancel, and when the form is to show another record,
;; which it cannot tell from a change of this one, so a wrong text would stay where the two have the same value.
(define (record-form-reset! el)
  (for* ([c (in-list (controls-of el))] [d (in-list (text-fields (cdr c)))]) (text-field-reset! d)))
;; A signal of the labels of the fields where what is typed is no value, and so is not in the record.
(define (record-form-pending el)
  (define each
    (for*/list ([c (in-list (controls-of el))] [d (in-list (text-fields (cdr c)))])
      (define label (field-label (car c)))
      (signal-map (lambda (pending?) (and pending? label)) (text-field-pending? d))))
  (if (null? each) (signal '()) (apply signal-map (lambda labels (remove-duplicates (filter values labels))) each)))
(define (first-focusable el) (findf element-focusable? (cons el (element-descendants el))))
(define (text-fields el) (filter text-field? (cons el (element-descendants el))))

;; Shows what is wrong with every field, gives the first wrong one the focus, and answers each one's label and problem:
;; '() when the form is right.
(define (record-form-check! el)
  (define wrong
    (for/list ([c (in-list (controls-of el))] [check! (in-list (hash-ref (element-data el) 'form-checks))]
               #:do [(define typed (for*/first ([d (in-list (text-fields (cdr c)))] [p (in-value (text-field-check! d))] #:when p) (cons p d)))
                     (define found (or typed (let ([p (check!)]) (and p (cons p (first-focusable (cdr c)))))))]
               #:when found)
      (vector (field-label (car c)) (car found) (cdr found))))
  (define r (element-root-of el))
  (when (and r (pair? wrong) (vector-ref (car wrong) 2)) (root-focus! r (vector-ref (car wrong) 2)))
  (for/list ([w (in-list wrong)]) (cons (vector-ref w 0) (vector-ref w 1))))
