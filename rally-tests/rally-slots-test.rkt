#lang racket/base
;; Properties by number (rally #797; docs/DESIGN.md §4): every type numbers its properties, an element keeps what it was given by those
;; numbers, and a read by number gives what the read by name gives.
(require rackunit racket/list racket/contract/base
         rally/private/tree/element rally/private/tree/property rally/private/tree/signal
         (only-in rally/private/tree/element/type element-type-specs element-type-defaults element-type-slot-count type-slot-index slot-limit)
         (only-in rally/private/tree/element/base base-properties base-count make-element-type)
         (only-in rally/private/tree/element/slots slot-set! slot-clear!)
         ;; every type Rally has
         (only-in rally) (only-in rally/grid) (only-in rally/dock) (only-in rally/editor) (only-in rally/diagram) (only-in rally/objects)
         (only-in rally/private/elements/text text text-type) (only-in rally/private/controls/simple checkbox button) (only-in rally/private/mechanisms/layout column)
         (only-in rally/private/mechanisms/style apply-style! style-rule) (only-in rally/private/drawing/theme theme-refine)
         (only-in rally/private/theme/default light-theme dark-theme)
         (only-in rally/private/host/headless make-headless headless-frame! headless-root) (only-in rally/private/runtime/root root-set-theme!))

;; ---- numbers ---------------------------------------------------------------------------------------------------------------

(define-element one #:properties (properties [alpha 1] [shared 'one-default measure] [beta 2]))
(define-element other #:properties (properties [gamma 3] [delta 4] [epsilon 5] [shared 'other-default]))
(define-element lacks #:properties (properties [zeta 6]))
;; one of its own with the name of one that every element has
(define-element wide #:properties (properties [mine 0] [width 12 measure #:contract (>=/c 0)]))

(test-case "the properties that every element has have one number everywhere, and a type's own follow in order"
  (for ([p (in-list base-properties)] [i (in-naturals)])
    (define name (property-spec-name p))
    (check-eqv? (property-spec-index (type-property one-type name)) i)
    (check-eqv? (property-spec-index (type-property other-type name)) i)
    (check-eqv? (property-spec-index (type-property text-type name)) i))
  (check-equal? (for/list ([n '(alpha shared beta)]) (property-spec-index (type-property one-type n)))
                (list base-count (+ base-count 1) (+ base-count 2)))
  (check-equal? (for/list ([n '(gamma delta epsilon shared)]) (property-spec-index (type-property other-type n)))
                (list base-count (+ base-count 1) (+ base-count 2) (+ base-count 3)))
  (check-eqv? (element-type-slot-count one-type) (+ base-count 3)))

(test-case "a type's own property with the name of one that every element has takes its number and its place"
  (check-eqv? (property-spec-index (type-property wide-type 'width)) (property-spec-index (type-property one-type 'width)))
  (check-eqv? (element-type-slot-count wide-type) (+ base-count 1))
  (check-eqv? (property (wide) 'width) 12)
  (check-eqv? (slot-property (wide) 'width) 12))

(test-case "every type: the specs and the defaults go by the numbers"
  (for ([c (in-list (element-types))])
    (define specs (element-type-specs c))
    (check-eqv? (vector-length specs) (hash-count (element-type-props c)))
    (for ([p (in-vector specs)] [i (in-naturals)])
      (check-eqv? (property-spec-index p) i)
      (check-eq? (type-property c (property-spec-name p)) p)
      (check-eq? (vector-ref (element-type-defaults c) i) (property-spec-default p)))))

(test-case "a type with more properties than the two words hold is refused where it is defined"
  (check-exn #rx"at most 120 properties"
             (lambda () (make-element-type 'huge #:properties (for/list ([i (in-range (add1 (- slot-limit base-count)))])
                                                                (make-property-spec (string->symbol (format "p~a" i)) 0)))))
  (check-not-exn (lambda () (make-element-type 'full #:properties (for/list ([i (in-range (- slot-limit base-count))])
                                                                    (make-property-spec (string->symbol (format "p~a" i)) 0))))))

;; ---- a literal name, read where the type is not known --------------------------------------------------------------------------

;; This function knows no type: `shared` has another number in each.
(define (index-of-shared el) (slot-index el 'shared))
(define (index-of-grow el) (slot-index el 'grow))
(test-case "a literal name resolves to each type's own number"
  (check-eqv? (index-of-shared (one)) (+ base-count 1))
  (check-eqv? (index-of-shared (other)) (+ base-count 3))
  (check-false (index-of-shared (lacks)))
  (check-eqv? (index-of-grow (one)) (index-of-grow (lacks)))
  ;; by a name that is not literal, and as a value
  (check-eqv? (slot-index (other) (string->symbol "shared")) (+ base-count 3))
  (check-equal? (map slot-index (list (one) (other)) '(shared shared)) (list (+ base-count 1) (+ base-count 3)))
  (check-exn #rx"lacks has no property shared" (lambda () (slot-property (lacks) 'shared)))
  (check-exn #rx"lacks has no property shared" (lambda () (property (lacks) 'shared))))

(test-case "a name that gets its number after a type was made is found in that type"
  (define later (string->symbol "zeta"))
  (define nn (property-name-number later))
  (check-eqv? (type-slot-index lacks-type nn) base-count)
  (check-eqv? (type-slot-index one-type nn) -1)
  (check-eqv? (property-name-number later) nn "a name has one number")
  (check-eqv? (type-slot-index one-type (property-name-number (string->symbol "nobody's"))) -1))

;; ---- what an element was given -------------------------------------------------------------------------------------------------

(test-case "values in both words, given in any order, set again and taken back"
  (define c (make-element-type 'many #:properties (for/list ([i (in-range 70)]) (make-property-spec (string->symbol (format "p~a" i)) 'd))))
  (define n (element-type-slot-count c))
  (for ([seed (in-range 20)])
    (define el (make-element c))
    (define model (make-hasheqv))
    (define (agree!)
      (for ([i (in-range n)]) (check-equal? (slot-ref el i) (hash-ref model i (lambda () (slot-ref (make-element c) i))) (format "seed ~a slot ~a" seed i)))
      (check-equal? (length (slot-values el)) (hash-count model)))
    (random-seed seed)
    (for ([step (in-range 200)])
      (define i (random n))
      (cond [(zero? (random 4)) (slot-clear! el i) (hash-remove! model i)]
            [else (define v (random 1000)) (slot-set! el i v) (hash-set! model i v)]))
    (agree!)))

;; A value that the property's contract takes: its default, or one of a few that most contracts take.
(define (a-value p)
  (define ok? (flat-contract-predicate (property-spec-contract p)))
  (for/first ([v (in-list (list (property-spec-default p) #t 7 "text" 'ltr '() (lambda () (void)) #f))] #:when (ok? v)) v))
(test-case "every type: after each property is set, the slots and the table hold the same, and both reads agree"
  (call-with-slot-checks
   (lambda ()
     (for ([c (in-list (element-types))])
       (define el (make-element c))
       (for ([p (in-vector (element-type-specs c))])
         (define name (property-spec-name p))
         (check-eq? (slot-property el name) (property el name))
         (define v (a-value p))
         (when (and v (property-accepts? p v))
           (set-property! el name v)
           (check-eq? (slot-ref el (property-spec-index p)) (hash-ref (element-locals el) name))))
       (check-equal? (sort (slot-values el) symbol<? #:key car) (sort (hash->list (element-locals el)) symbol<? #:key car)
                     (format "~a" (element-type-name c)))
       (for ([name (in-list (map car (slot-values el)))] [k (in-naturals)] #:when (even? k)) (clear-property! el name))
       (check-equal? (sort (slot-values el) symbol<? #:key car) (sort (hash->list (element-locals el)) symbol<? #:key car))
       (for ([p (in-vector (element-type-specs c))]) (property el (property-spec-name p)))))))

(test-case "a constructor's arguments, a bound signal and a control's own change are in the slots"
  (call-with-slot-checks
   (lambda ()
     (define s (signal "a"))
     (define t (text s #:width 40 #:grow 1))
     (check-equal? (sort (slot-values t) symbol<? #:key car) '((grow . 1) (text . "a") (width . 40)))
     (define b (checkbox "b"))
     (set-uncontrolled! b 'checked? #t)
     (check-eq? (cdr (assq 'checked? (slot-values b))) #t)
     (check-eq? (property b 'checked?) #t))))

(test-case "the check says when the two differ"
  (define el (one #:alpha 5))
  (slot-set! el (slot-index el 'alpha) 6)
  (check-exn #rx"differs" (lambda () (call-with-slot-checks (lambda () (property el 'alpha)))))
  ;; off, also in a run that has it on for everything (RALLY_CHECK_SLOTS)
  (check-slots! #f)
  (check-eqv? (property el 'alpha) 5 "and nothing is compared where it is off"))

;; ---- a style, by number (rally #798) -------------------------------------------------------------------------------------------

(define (given-names st c)
  (for/list ([v (in-vector (resolved-style-given st))] [p (in-vector (element-type-specs c))] #:unless (eq? v (resolved-style-given-none)))
    (property-spec-name p)))
;; What a style gives nothing for: what a new element's style has everywhere
(define (resolved-style-given-none) (vector-ref (resolved-style-given (element-resolved-style (lacks))) 0))

(test-case "a new element has its type's style that gives nothing, and all of a type share it"
  (define a (one)) (define b (one))
  (check-eq? (element-resolved-style a) (element-resolved-style b))
  (check-equal? (given-names (element-resolved-style a) one-type) '())
  (check-equal? (resolved-style-resolved (element-resolved-style a)) (element-type-defaults one-type))
  (check-equal? (element-style-map a) (hasheq)))

(test-case "two buttons in one state share one style; pressing one gives it another; a theme change gives new ones"
  (call-with-slot-checks
   (lambda ()
     (define a (button "a")) (define b (button "b"))
     (define hl (make-headless (column a b) #:theme light-theme))
     (headless-frame! hl)
     (define shared (element-resolved-style a))
     (check-eq? (element-resolved-style b) shared)
     (check-eq? (element-style-map a) (element-style-map b))
     (check-not-false (memq 'background (given-names shared (element-own-type a))) "the theme's rules are in it by number")
     (add-state! a 'pressed)
     (headless-frame! hl)
     (check-not-eq? (element-resolved-style a) shared)
     (check-eq? (element-resolved-style b) shared)
     (remove-state! a 'pressed)
     (headless-frame! hl)
     (check-eq? (element-resolved-style a) shared "and the one it had comes back")
     (root-set-theme! (headless-root hl) dark-theme)
     (headless-frame! hl)
     (check-not-eq? (element-resolved-style a) shared)
     (check-eq? (element-resolved-style a) (element-resolved-style b)))))

(test-case "a rule for a name that is no property of the type is kept by name, beside the numbers"
  (define t (theme-refine light-theme 'one (list (style-rule 'alpha 7 'grow 2 'background 'accent 'transition 'soon))))
  (define el (one))
  (apply-style! el t)
  (define st (element-resolved-style el))
  (check-equal? (sort (given-names st one-type) symbol<?) '(alpha grow))
  (check-equal? (resolved-style-extra st) (hasheq 'background 'accent 'transition 'soon))
  (check-equal? (element-style-map el) (hasheq 'alpha 7 'grow 2 'background 'accent 'transition 'soon))
  (call-with-slot-checks
   (lambda ()
     (check-eqv? (property el 'alpha) 7)
     (check-eqv? (slot-property el 'grow) 2)
     (check-eqv? (property el 'beta) 2)))
  ;; what the element was given goes before its style
  (set-property! el 'alpha 9)
  (check-eqv? (slot-property el 'alpha) 9))

(test-case "every type, light and dark: what a style gives, what a read falls to and the defaults agree by number"
  (call-with-slot-checks
   (lambda ()
     (for* ([t (in-list (list light-theme dark-theme))] [c (in-list (element-types))])
       (define el (make-element c))
       (apply-style! el t)
       (define st (element-resolved-style el))
       (define m (resolved-style-map st))
       (for ([p (in-vector (element-type-specs c))] [i (in-naturals)])
         (define name (property-spec-name p))
         (define g (vector-ref (resolved-style-given st) i))
         (cond [(hash-has-key? m name) (check-eq? g (hash-ref m name)) (check-eq? (vector-ref (resolved-style-resolved st) i) g)]
               [else (check-eq? g (resolved-style-given-none))
                     (check-eq? (vector-ref (resolved-style-resolved st) i) (vector-ref (element-type-defaults c) i))])
         (check-eq? (slot-property el name) (property el name)))
       (for ([(name v) (in-hash (resolved-style-extra st))])
         (check-false (type-property c name))
         (check-eq? (hash-ref m name) v))
       (check-eqv? (+ (hash-count (resolved-style-extra st)) (length (given-names st c))) (hash-count m))))))

(test-case "a style that gives context is seen below at once"
  (define inner (one))
  (define outer (column inner))
  (check-eq? (property inner 'direction) 'ltr)
  (set-element-style-map! outer (hasheq 'direction 'rtl))
  (check-eq? (property inner 'direction) 'rtl)
  (set-element-style-map! outer (hasheq))
  (check-eq? (property inner 'direction) 'ltr))
