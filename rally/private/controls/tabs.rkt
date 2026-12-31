#lang racket/base
;; Tabs (layer 4; design §11): a function over a strip of tabs (elements/tab-strip.rkt) and a signal-view, one page at a time.
;; The strip is one stop in the Tab order; Left and Right (mirrored right to left), Home and End choose a tab and show its page
;; at once (the WAI-ARIA tabs pattern with automatic activation). From inside a page, Mod+Page Up and Mod+Page Down do.
;;
;;   (tabs (list (tab 'library "Library" library-panel) (tab 'outline "Outline" (lambda () (outline-panel)) #:icon 'document))
;;         #:value 'library #:on-change (lambda (id) ...))
;;   (tabs files-as-tabs #:value current #:on-close close-file! #:on-reorder put-in-order!)       files-as-tabs: a signal of a list
;;
;; A tab is told by its id. A page is an element, or a thunk that makes it the first time its tab is chosen; a made page is
;; kept while its id is among the tabs, so its state (scroll, selection) survives switching. #:value is an id or a signal of
;; one: bound, the tabs show the signal and report a choice through on-change; given a plain id, or none, which is the first
;; tab's, they keep their own. An id that no tab has is none chosen, and no page. #:on-close, #:on-reorder, #:overflow and
;; #:placement are the strip's. Every other keyword is the stack's.
(require "../base/contract.rkt" racket/list "../tree/element.rkt" (only-in "../runtime/element-services.rkt" element-root-of root-focused root-focus! element-after-layout!) "../tree/signal.rkt" "../mechanisms/layout.rkt" "../elements/tab-strip.rkt"
         "../elements/signal-view.rkt" "../paint-kit/base.rkt" (only-in "../drawing/icon.rkt" icon-name?))
(define page/c (or/c element? (-> element?)))
(provide tabs
         (contract-out
          [tab (->* (any/c string? page/c)
                    (#:icon (or/c #f icon-name?) #:edited? any/c #:closable? any/c #:tooltip (or/c #f string?) #:context-menu menu/c) tab?)]
          [tab? (-> any/c boolean?)]
          [tab-id (-> tab? any/c)]
          [tab-label (-> tab? string?)]
          [tab-page (-> tab? page/c)]
          [tab-icon (-> tab? (or/c #f icon-name?))]
          [tabs? (-> any/c boolean?)]
          [tabs-strip (-> tabs? element?)]
          [tabs-value (-> tabs? any/c)]
          [tabs-current-page (-> tabs? (or/c #f element?))]))

;; A page and the tab that shows it, as the strip has it.
(struct tab-entry (item page))
(define (tab id label page #:icon [icon #f] #:edited? [edited? #f] #:closable? [closable? #t] #:tooltip [tooltip #f] #:context-menu [menu #f])
  (tab-entry (tab-item id label #:icon icon #:edited? edited? #:closable? closable? #:tooltip tooltip #:context-menu menu) page))
(define (tab? v) (tab-entry? v))
(define (tab-id t) (tab-item-id (tab-entry-item t)))
(define (tab-label t) (tab-item-title (tab-entry-item t)))
(define (tab-page t) (tab-entry-page t))
(define (tab-icon t) (tab-item-icon (tab-entry-item t)))

(struct parts (strip pages value))

(define-control tabs stack-type #:without '(orientation)
  (properties [value #f]
              [on-change #f #:contract (or/c #f (takes/c (-> any/c any)))]
              [on-close #f #:contract (or/c #f (takes/c (-> any/c any)))]
              [on-reorder #f #:contract (or/c #f (takes/c (-> list? any)))]
              [overflow 'menu #:contract (or/c 'menu 'scroll)]
              [placement 'top #:contract placement/c]
              [name #f #:contract (or/c #f string?)])
  (lambda (opts pass entries)
    (define given (hash-ref opts '#:value))
    (define list-now (if (signal? entries) entries (signal entries)))
    (define (entry-of id) (for/first ([t (in-list (signal-ref list-now))] #:when (equal? (tab-id t) id)) t))
    (define current
      (cond [(signal? given) given]
            [given (signal given)]
            [else (signal (let ([ts (signal-peek list-now)]) (and (pair? ts) (tab-id (car ts)))))]))
    (define on-change (hash-ref opts '#:on-change))
    (define on-close (hash-ref opts '#:on-close))
    (define placement (hash-ref opts '#:placement))
    (define strip
      (tab-strip #:tabs (signal-map (lambda (ts) (map tab-entry-item ts)) list-now) #:value current #:placement placement
                 #:overflow (hash-ref opts '#:overflow) #:name (hash-ref opts '#:name)
                 #:on-change (lambda (id)
                               (unless (signal? given) (signal-set! current id))
                               (when on-change (on-change id)))
                 #:on-close on-close #:on-reorder (hash-ref opts '#:on-reorder)))
    (mark-control! strip 'tabs)      ; the panel around it means nothing of its own
    (define (page-of id)
      (define t (and id (entry-of id)))
      (define p (if t (tab-page t) (column)))
      (if (procedure? p) (p) p))
    (define shown (computed (lambda () (let ([t (entry-of (signal-ref current))]) (and t (tab-id t))))))
    ;; from inside a page: the focus goes with it into the page that shows then, to what had it there last, or the first thing that can
    (define last-focused (make-weak-hasheq))      ; a page -> an element in it
    (define ((from-inside go!))
      (define r (element-root-of pages))
      (define was (and r (root-focused r)))
      (when was (hash-set! last-focused (signal-view-child pages) (make-weak-box was)))
      (go!)
      (element-after-layout! pages
        (lambda ()
          (define f (and r (root-focused r)))
          (unless (and f (memq pages (element-ancestors f)))
            (define page (signal-view-child pages))
            (define inside (cons page (element-descendants page)))
            (define before (let ([b (hash-ref last-focused page #f)]) (and b (weak-box-value b))))
            (root-focus! r (cond [(and before (memq before inside) (element-focusable? before)) before]
                                 [else (or (findf element-focusable? inside) strip)]))))))
    (define keys
      (let ([switch (hash '(meta page-up) (from-inside (lambda () (tab-strip-step! strip -1))) '(meta page-down) (from-inside (lambda () (tab-strip-step! strip 1))))])
        (if on-close (hash-set switch '(meta #\w) (from-inside (lambda () (tab-strip-close! strip)))) switch)))
    (define pages
      (signal-view shown page-of #:keep? #t #:grow 1 #:keys keys #:role 'tab-panel
                   #:name (computed (lambda () (let ([t (entry-of (signal-ref current))]) (and t (tab-label t)))))))
    (tab-strip-panel! strip pages)
    (define el
      (keyword-apply pass '(#:orientation #:style) (list (if (memq placement '(start end)) 'horizontal 'vertical) 'tabs) stack
                     (if (memq placement '(bottom end)) (list pages strip) (list strip pages))))
    (hash-set! (element-data el) 'tabs (parts strip pages current))
    (unless (signal? given) (own-signal! el 'value current))
    ;; a page goes with its tab: another tab with the same id later has a page of its own
    (while-attached! el (lambda ()
                          (signal-observe! list-now (lambda (ts) (signal-view-keep-only! pages (lambda (id) (member id (map tab-id ts))))))))))

(define (tabs-parts el) (hash-ref (element-data el) 'tabs))
(define (tabs? v) (control? v 'tabs))
;; The strip, which passes the focus to its chosen tab; the chosen tab's id; the page shown, or #f.
(define (tabs-strip el) (parts-strip (tabs-parts el)))
(define (tabs-value el) (signal-ref (parts-value (tabs-parts el))))
(define (tabs-current-page el)
  (define view (parts-pages (tabs-parts el)))
  (and (property view 'value) (signal-view-child view)))
