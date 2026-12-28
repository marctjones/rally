#lang racket/base
;; What an inspector says of an element, a frame or an event, as data (layer 3; rally #15): inspector.rkt shows it.
;;
;;   (element-title el)              "button “Save”": the control it is, or its type, and its name or its text
;;   (element-at root x y)           the deepest element that shows there, popups first, whether it takes the pointer or not
;;   (property-facts el)             a fact for each property, those that are not the default's first
;;   (layout-facts el)  (accessibility-facts el)
;;   (event-title e)                 "key-down s with meta"
(require "../base/contract.rkt" racket/list racket/string (only-in racket/format ~a ~r)
         "../tree/element.rkt" "../tree/property.rkt" "../base/geom.rkt" "../mechanisms/input.rkt" "root.rkt" "../tree/semantics.rkt" "../mechanisms/accessibility.rkt" "../base/words.rkt")
(provide
 (contract-out
  [struct fact ([name string?] [value string?] [source (or/c #f 'argument 'signal 'style 'context 'default)])]
  [element-title (-> element? string?)]
  [element-at (-> root? real? real? (or/c #f element?))]
  [property-facts (-> element? (listof fact?))]
  [layout-facts (-> element? (listof fact?))]
  [accessibility-facts (-> element? (listof fact?))]
  [event-title (-> event? string?)]
  [brief (-> any/c string?)]))

;; source: where a property's value came from, #f for what is no property.
(struct fact (name value source) #:transparent)

;; A value on one line. What it prints with is the application's, and may raise.
(define (brief v)
  (define text
    (with-handlers ([exn:fail? (lambda (e) "#<cannot be printed>")])
      (parameterize ([error-print-width 160]) (cond [(string? v) (format "~s" v)] [(procedure? v) (format "~a" v)] [else (format "~.v" v)]))))
  (define line (string-replace text "\n" " "))
  (if (> (string-length line) 160) (string-append (substring line 0 159) "\u2026") line))

(define (element-title el)
  (define type (element-type el))
  (define (own name) (and (type-property type name) (let ([v (property el name)]) (and (string? v) (not (string=? v "")) v))))
  (define said (or (own 'name) (own 'text) (semantics-name (element-semantics el))))
  (define short (and said (let ([s (car (string-split said "\n" #:trim? #f))]) (if (> (string-length s) 40) (string-append (substring s 0 39) "\u2026") s))))
  (define key (element-key el))
  (string-append (symbol->string (or (element-control el) (element-type-name type)))
                 (if short (format " \u201c~a\u201d" short) "")
                 (if key (format " ~a" (if (symbol? key) key (brief key))) "")))

(define (element-at r x y)
  (for/or ([top (in-list (append (root-overlays r) (list (root-element r))))])
    (let find ([el top] [ox 0] [oy 0])
      (define b (element-bounds el))
      (define-values (lx ly) (values (- x ox (rect-x b)) (- y oy (rect-y b))))
      (and (element-visible? el) (<= 0 lx) (< lx (rect-w b)) (<= 0 ly) (< ly (rect-h b))
           (or (for/or ([k (in-list (reverse (element-children el)))]) (find k (+ ox (rect-x b)) (+ oy (rect-y b)))) el)))))

(define (property-facts el)
  (define facts
    (for/list ([p (in-list (sort (type-properties (element-type el)) symbol<? #:key property-spec-name))])
      (define name (property-spec-name p))
      (define-values (v source) (property-source el name))
      (fact (symbol->string name) (brief v) (if (and (eq? source 'argument) (element-binding el name)) 'signal source))))
  (define-values (defaults others) (partition (lambda (f) (eq? (fact-source f) 'default)) facts))
  (append others defaults))

(define (num v) (if (rational? v) (~r v #:precision 2) "\u221e"))
(define (rect-text b) (format "~a, ~a, ~a \u00d7 ~a" (num (rect-x b)) (num (rect-y b)) (num (rect-w b)) (num (rect-h b))))
(define (layout-facts el)
  (define c (element-last-c el))
  (define (span lo hi) (if (= lo hi) (num lo) (format "~a\u2013~a" (num lo) (num hi))))
  (list (fact (word 'in-parent) (rect-text (element-bounds el)) #f)
        (fact (word 'in-window) (rect-text (element-absolute-bounds el)) #f)
        (fact (word 'allowed) (if c (format "~a \u00d7 ~a" (span (constraints-min-w c) (constraints-max-w c)) (span (constraints-min-h c) (constraints-max-h c))) (word 'none)) #f)
        (fact (word 'contains-change) (word (if (eq? (element-boundary? el) #t) 'yes 'no)) #f)))

(define (accessibility-facts el)
  (define s (element-semantics el))
  (define (listed xs) (if (null? xs) (word 'none) (string-join (map ~a xs) ", ")))
  (list* (fact (word 'role) (~a (semantics-role s)) #f)
         (fact (word 'name) (or (semantics-name s) (word 'none)) #f)
         (fact (word 'value) (cond [(semantics-value s) => ~a] [else (word 'none)]) #f)
         (fact (word 'states) (listed (semantics-states s)) #f)
         (fact (word 'actions) (listed (sort (hash-keys (semantics-actions s)) symbol<?)) #f)
         (fact (word 'live) (cond [(semantics-live s) => ~a] [else (word 'no)]) #f)
         (for/list ([x (in-list (semantics-extras s))]) (fact (~a (car x)) (brief (cdr x)) #f))))

(define (event-title e)
  (define what
    (cond [(key-event? e) (key-event-key e)]
          [(text-event? e) (brief (text-event-text e))]
          [(pointer-event? e) (format "~a, ~a" (num (pointer-event-x e)) (num (pointer-event-y e)))]
          [(wheel-event? e) (format "~a, ~a" (num (wheel-event-dx e)) (num (wheel-event-dy e)))]
          [(gesture-event? e) (case (event-type e)
                                [(pinch) (num (gesture-event-scale e))]
                                [(rotate) (num (gesture-event-angle e))]
                                [else (gesture-event-direction e)])]
          [else #f]))
  (string-join (append (list (~a (event-type e))) (if what (list (~a what)) '()) (map ~a (event-mods e))) " "))
