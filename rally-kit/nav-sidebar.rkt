#lang racket/base
;; A navigation sidebar (#235): the sections of a window in a list at one side, and the page of the chosen one beside it.
;;
;;   (nav-sidebar (list (tab "General" (lambda () (general-page)) #:icon 'settings)
;;                      (tab "Accounts" (lambda () (accounts-page)))))
;;
;; The pages are tabs, as for `tabs`. A page is made the first time it is shown and then kept, with what was typed and
;; scrolled in it. The divider between the two can be moved.
(require racket/contract/base racket/list "../rally/main.rkt" "../rally/element.rkt" "words.rkt" "private/parts.rkt")
(provide nav-sidebar)

(define-control nav-sidebar split-pane-type #:without '(orientation position)
  (properties [selection 0 #:contract exact-nonnegative-integer?]
              [on-change #f #:contract (or/c #f (takes/c (-> exact-nonnegative-integer? any)))]
              [sidebar-width 200 #:contract (>=/c 0)]
              [name #f #:contract (or/c #f string?)])
  (lambda (opts pass pages)
    (unless (and (list? pages) (andmap tab? pages)) (raise-argument-error 'nav-sidebar "(listof tab?)" pages))
    (define-values (current choose!) (choosing (hash-ref opts '#:selection) (hash-ref opts '#:on-change)))
    (define (page-at i) (list-ref pages i))
    (define (make i)
      (define p (tab-page (page-at i)))
      (if (element? p) p (p)))
    (define name (or (hash-ref opts '#:name) (kit-word 'sections)))
    (pass split-pane #:name name #:position (hash-ref opts '#:sidebar-width) #:min 120
          (column #:role 'navigation
                  (list-view #:source (list-source (range (length pages))
                                                   #:label (lambda (i) (tab-label (page-at i)))
                                                   #:current? (lambda (i) (= i (signal-peek current)))
                                                   #:icon (lambda (i) (tab-icon (page-at i))))
                             #:name name #:grow 1
                             #:selected current #:on-select choose!))
          (signal-view current make #:keep? #t))))
