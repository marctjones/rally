#lang racket/base
;; A navigation sidebar (#235): the sections of a window in a list at one side, and the page of the chosen one beside it.
;;
;;   (nav-sidebar (list (tab 'general "General" (lambda () (general-page)) #:icon 'settings)
;;                      (tab 'accounts "Accounts" (lambda () (accounts-page))))
;;                #:value section)
;;
;; The pages are tabs, as for `tabs`, and #:value is the id of the one shown, or a signal of it. A page is made the first time it is
;; shown and then kept, with what was typed and scrolled in it. The divider between the two can be moved; the list collapses when it is
;; dragged small, or by Return on the divider. #:collapsed? says whether it is, a value or a signal, and #:on-collapse hears of it.
(require racket/contract/base racket/list "../rally/main.rkt" "../rally/element.rkt" "words.rkt" "private/parts.rkt")
(provide nav-sidebar)

(define-control nav-sidebar split-view-type #:without '(orientation value)
  (properties [value the-first]
              [on-change #f #:contract (or/c #f (takes/c (-> any/c any)))]
              [sidebar-width 200 #:contract (>=/c 0)]
              [collapsed? #f #:contract boolean?]
              [on-collapse #f #:contract (or/c #f (takes/c (-> boolean? any)))]
              [name #f #:contract (or/c #f string?)])
  (lambda (opts pass pages)
    (unless (and (list? pages) (andmap tab? pages)) (raise-argument-error 'nav-sidebar "(listof tab?)" pages))
    (define-values (current choose!) (choosing (first-if-none (hash-ref opts '#:value) (map tab-id pages)) (hash-ref opts '#:on-change)))
    (define (page-of id) (findf (lambda (p) (equal? (tab-id p) id)) pages))
    (define (make id)
      (define t (page-of id))
      (define p (if t (tab-page t) (column)))
      (if (element? p) p (p)))
    (define name (or (hash-ref opts '#:name) (kit-word 'sections)))
    (define on-collapse (hash-ref opts '#:on-collapse))
    (pass split-view #:on-collapse (and on-collapse (lambda (id collapsed?) (on-collapse collapsed?)))
          (split-item #:id 'sections #:name name #:size (hash-ref opts '#:sidebar-width) #:min 120 #:collapsible? #t #:collapsed? (hash-ref opts '#:collapsed?)
                      (list-view #:source (list-source (map tab-id pages)
                                                       #:label (lambda (id) (tab-label (page-of id)))
                                                       #:icon (lambda (id) (tab-icon (page-of id))))
                                 #:name name
                                 #:selected current #:on-select choose!))
          (split-item #:id 'page (signal-view current make #:keep? #t)))))
