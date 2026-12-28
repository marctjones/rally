#lang racket/base
;; Tabs (layer 4; design §11): a function over stack, items and dyn. A strip of labels over one page
;; at a time. The strip is one stop in the Tab order; Left and Right (mirrored right to left), Home
;; and End choose a tab and show its page at once (the WAI-ARIA tabs pattern with automatic
;; activation). A click on a label chooses it.
;;
;;   (tabs (list (tab "Library" library-panel) (tab "Outline" (lambda () (outline-panel)) #:icon 'document))
;;         #:selected 0 #:on-change (lambda (i) ...))
;;
;; A page is an element, or a thunk that makes it the first time its tab is chosen; a made page is
;; kept, so its state (scroll, selection) survives switching. #:selected is an index or an
;; signal of one: bound, the tabs show the signal and report a choice through on-change;
;; given a plain index, they keep their own. Every other keyword is the stack's. The element style
;; 'tab-list styles the strip.
(require "../base/contract.rkt" racket/list "../tree/element.rkt" "../tree/signal.rkt" "../mechanisms/layout.rkt" "../mechanisms/item-source.rkt"
         "../elements/list-view.rkt" "../elements/signal-view.rkt" "../paint-kit/base.rkt")
(define page/c (or/c element? (-> element?)))
(provide tabs
         (contract-out
          [tab (->* (string? page/c) (#:icon (or/c #f symbol?)) tab?)]
          [tab? (-> any/c boolean?)]
          [tab-label (-> tab? string?)]
          [tab-page (-> tab? page/c)]
          [tab-icon (-> tab? (or/c #f symbol?))]
          [tabs? (-> any/c boolean?)]
          [tabs-strip (-> tabs? element?)]
          [tabs-selected (-> tabs? (or/c #f exact-nonnegative-integer?))]
          [tabs-current-page (-> tabs? (or/c #f element?))]))

(struct tab-entry (label page icon))
(define (tab label page #:icon [icon #f]) (tab-entry label page icon))
(define (tab? v) (tab-entry? v))
(define (tab-label t) (tab-entry-label t))
(define (tab-page t) (tab-entry-page t))
(define (tab-icon t) (tab-entry-icon t))

(define-control tabs stack-type
  (properties [selected 0 #:contract (or/c #f exact-nonnegative-integer?)]
              [on-change #f #:contract (or/c #f (takes/c (-> exact-nonnegative-integer? any)))]
              [name #f #:contract (or/c #f string?)])
  (lambda (opts pass entries)
    (define given (hash-ref opts '#:selected 0))
    (define current (if (signal? given) given (signal given)))
    (define on-change (hash-ref opts '#:on-change #f))
    (define (choose! i)
      (unless (eqv? i (signal-ref current))
        (unless (signal? given) (signal-set! current i))
        (when on-change (on-change i))))
    (define strip
      (list-view #:source (list-source (range (length entries))
                                   #:label (lambda (i) (tab-label (list-ref entries i)))
                                   #:icon (lambda (i) (tab-icon (list-ref entries i))))
             #:role 'tab-list #:style 'tab-list #:name (hash-ref opts '#:name #f) #:selected current #:on-select choose!))
    (mark-control! strip 'tabs)      ; the panel around it means nothing of its own
    (define page
      (signal-view current #:keep? #t #:grow 1
           (lambda (i)
             (define p (and i (< -1 i (length entries)) (tab-page (list-ref entries i))))
             (cond [(procedure? p) (p)] [p] [else (column)]))))
    (define el (pass stack #:style 'tabs strip page))
    (hash-set! (element-data el) 'tabs (vector strip page current))
    (unless (signal? given) (own-signal! el 'selected current))
    el))

(define (tabs-part el i) (vector-ref (hash-ref (element-data el) 'tabs) i))
(define (tabs? v) (control? v 'tabs))
;; The strip, which has the focus; the chosen index; the page shown.
(define (tabs-strip el) (tabs-part el 0))
(define (tabs-selected el) (signal-ref (tabs-part el 2)))
(define (tabs-current-page el) (signal-view-child (tabs-part el 1)))
