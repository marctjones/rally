#lang racket/base
;; Element styles (layer 2; design §6, "Themes instead of selectors"). A element style is an ordered
;; list of rules for one element class; a rule matches on exactly three things, the element's
;; states, a part, and a style class the application assigned, and sets property values. Rules
;; apply in order and the last match wins; there is no specificity arithmetic.
;;
;;   (rule #:states '(hover) #:part #f #:class #f 'prop value ...)
;;   (resolve-look theme class-name part states style-class)   -> (values style-map theme-map)
;;   (apply-style! el)                                           sets the element's two maps
;;
;; Resolution is a pure function of its arguments, memoised, so elements in the same state share
;; one immutable map and a state change is one lookup. Setting 'draw in a rule swaps the painter.
(require racket/list "theme.rkt" "element.rkt")
(provide (struct-out rule) rule* resolve-look apply-style! clear-style-cache!)

;; states: every one must be among the element's; part: #f matches the element itself;
;; class: #f matches any style class. values: a hasheq of property -> value.
(struct rule (states part class values) #:transparent)
(define (rule* #:states [states '()] #:part [part #f] #:class [class #f] . kvs)
  (unless (even? (length kvs)) (raise-arguments-error 'rule "property and value pairs expected" "given" kvs))
  (rule states part class
        (for/hasheq ([k (in-list kvs)] [v (in-list (cdr kvs))] [i (in-naturals)] #:when (even? i)) (values k v))))

(define (matches? r part states style-class)
  (and (equal? (rule-part r) part)
       (or (not (rule-class r)) (eq? (rule-class r) style-class))
       (for/and ([s (in-list (rule-states r))]) (memq s states))))

(define (fold-rules rules part states style-class)
  (for/fold ([m (hasheq)]) ([r (in-list rules)] #:when (matches? r part states style-class))
    (for/fold ([m m]) ([(k v) (in-hash (rule-values r))]) (hash-set m k v))))

(define cache (make-weak-hasheq))       ; theme -> (hash key -> (cons style theme))
(define (clear-style-cache!) (hash-clear! cache))
(define (resolve-look t class-name part states style-class)
  (define key (list class-name part (sort states symbol<?) style-class))
  (define per-theme (hash-ref! cache t make-hash))
  (define hit
    (hash-ref! per-theme key
               (lambda ()
                 (define-values (control app) (theme-control-rules t class-name))
                 (cons (fold-rules app part states style-class) (fold-rules control part states style-class)))))
  (values (car hit) (cdr hit)))

;; An element's maps for its theme, class, states and style class. A class with no rules of its own
;; uses its nearest ancestor class's.
;; An element with a 'control property is styled by that control's theme instead of its class's.
(define (apply-style! el t)
  (define states (element-style-states el))
  (define sc (prop-ref el 'style-class))
  (define control (prop-ref el 'style))
  (define-values (s th)
    (if control
        (resolve-look t control #f states sc)
        (let loop ([c (element-type el)])
          (define-values (s th) (resolve-look t (element-type-name c) #f states sc))
          (if (and (hash-empty? s) (hash-empty? th) (element-type-super c)) (loop (element-type-super c)) (values s th)))))
  (set-element-maps! el s th)
  (clear-flag! el 'style))
