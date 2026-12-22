#lang racket/base
;; A property list (#242): the settings of one thing, each a label and a field for its value, in groups that open and close.
;;
;;   (property-list
;;    (list (property-group "Size" (list (property-row "Width" width #:min 1 #:on-change (lambda (w) (signal-set! width w)))))
;;          (property-row "Visible" visible #:on-change (lambda (v) (signal-set! visible v)))
;;          (property-row "Font" font #:choices '("Serif" "Sans") #:on-change (lambda (f) (signal-set! font f)))))
;;
;; The value says which field a row has: a boolean a check box, a string a text field, a number a number field, or a slider
;; with #:slider?, and with #:choices a choice among them. The label names the field.
(require racket/contract/base racket/list "../main.rkt" "../element.rkt" "private/parts.rkt")
(provide property-list
         (contract-out
          [property-row (->* (string? any/c)
                             (#:on-change (or/c #f (-> any/c any)) #:choices (or/c #f (listof string?))
                              #:min real? #:max real? #:step (and/c rational? positive?)
                              #:decimals exact-nonnegative-integer? #:slider? boolean?)
                             property-row?)]
          [property-row? (-> any/c boolean?)]
          [property-group (->* (string? (listof property-row?)) (#:open? boolean?) property-group?)]
          [property-group? (-> any/c boolean?)]))

(struct entry (label value on-change choices min max step decimals slider?))
(struct group (title rows open?))

(define (property-row label value #:on-change [on-change #f] #:choices [choices #f]
                      #:min [low -inf.0] #:max [high +inf.0] #:step [step 1] #:decimals [decimals 0] #:slider? [slider? #f])
  (entry label value on-change choices low high step decimals slider?))
(define (property-row? v) (entry? v))
(define (property-group title rows #:open? [open? #t]) (group title rows open?))
(define (property-group? v) (group? v))

(define (editor e)
  (define label (entry-label e))
  (define-values (current choose!) (choosing (entry-value e) (entry-on-change e)))
  (define now (signal-peek current))
  (cond
    [(entry-choices e)
     => (lambda (choices)
          (choice choices #:name label
                  #:selection (signal-map (lambda (v) (index-of choices v)) current)
                  #:on-change (lambda (i) (choose! (list-ref choices i)))))]
    [(boolean? now) (checkbox "" #:name label #:checked? current #:on-change choose!)]
    [(string? now) (text-field current #:name label #:on-change choose!)]
    [(not (real? now)) (raise-argument-error 'property-list "(or/c boolean? string? real?), or #:choices" now)]
    [(entry-slider? e)
     (unless (and (rational? (entry-min e)) (rational? (entry-max e)))
       (raise-arguments-error 'property-list "a slider needs #:min and #:max" "label" label))
     (slider #:name label #:value current #:min (entry-min e) #:max (entry-max e) #:step (entry-step e) #:on-change choose!)]
    [else
     (number-field current #:name label #:min (entry-min e) #:max (entry-max e) #:step (entry-step e)
                   #:decimals (entry-decimals e) #:on-change choose!)]))

;; The labels in one column of this width, so that they line up in every group.
(define (rows->grid rows label-width)
  (grid #:columns (list (px label-width) (fr 1)) #:rows (for/list ([_ (in-list rows)]) auto) #:column-gap 12 #:row-gap 6
        (for/list ([e (in-list rows)] [i (in-naturals)])
          (list (text (entry-label e) #:grid-row i #:grid-column 0 #:align-self 'center #:wrap? #t)
                (row #:grid-row i #:grid-column 1 #:align 'center (editor e))))))

(define (section g label-width)
  (define open? (signal (group-open? g)))
  (column #:gap 6
          (button (row #:gap 6 #:align 'center
                       (icon (signal-map (lambda (o) (if o 'chevron-down 'chevron-right)) open?) #:size 12)
                       (text (group-title g) #:style-class 'heading))
                  #:name (group-title g) #:style-class 'subtle #:align-self 'start #:expanded? open?
                  #:action (lambda () (signal-update! open? not)))
          (reveal #:open? open? (rows->grid (group-rows g) label-width))))

(define property-list
  (control-procedure 'property-list stack-type #:without '(orientation)
    (properties [label-width 140 #:contract (>=/c 0)] [gap 8 #:contract (>=/c 0)])
    (lambda (opts pass entries)
      (unless (and (list? entries) (andmap (lambda (v) (or (entry? v) (group? v))) entries))
        (raise-argument-error 'property-list "(listof (or/c property-row? property-group?))" entries))
      (define label-width (hash-ref opts '#:label-width))
      ;; rows that follow each other share a grid
      (define parts
        (let next ([left entries])
          (cond [(null? left) '()]
                [(group? (car left)) (cons (section (car left) label-width) (next (cdr left)))]
                [else (define-values (rows rest) (splitf-at left entry?))
                      (cons (rows->grid rows label-width) (next rest))])))
      (pass column #:role 'group #:gap (hash-ref opts '#:gap) parts))))
