#lang racket/base
;; A pager (#236): pages shown one at a time, with a button back, one forward and a dot for each.
;;
;;   (pager (list (lambda () (welcome)) (lambda () (tour))) #:name "Getting started")
;;
;; The buttons, the dots (with the arrows) and Page Up and Page Down go to the same pages. A page is made the first time it
;; is shown and then kept. A screen reader hears which page of how many when it changes.
(require racket/contract/base racket/list "../rally/main.rkt" "../rally/draw.rkt" "../rally/element.rkt" "words.rkt" "private/parts.rkt")
(provide pager)

(define side 8)
(define ((draw-dot chosen?) g w h look)
  (define-values (x y) (values (/ (- w side) 2) (/ (- h side) 2)))
  ;; filled or a ring, so that the two differ by more than their colour
  (if chosen?
      (fill-rounded-rect! g (look-ref look 'foreground) x y side side (/ side 2))
      (stroke-rounded-rect! g (look-ref look 'border) 1 (+ x 0.5) (+ y 0.5) (- side 1) (- side 1) (/ (- side 1) 2))))

(define-control pager stack-type #:without '(orientation align roving role keys)
  (properties [selection 0 #:contract exact-nonnegative-integer?]
              [on-change #f #:contract (or/c #f (takes/c (-> exact-nonnegative-integer? any)))]
              [name #f #:contract (or/c #f string?)])
  (lambda (opts pass pages)
    (unless (and (list? pages) (pair? pages)) (raise-argument-error 'pager "(non-empty-listof (or/c element? (-> element?)))" pages))
    (define n (length pages))
    (define-values (current choose!) (choosing (hash-ref opts '#:selection) (hash-ref opts '#:on-change)))
    (define (go! i) (choose! (max 0 (min (sub1 n) i))))
    (define (step! by) (go! (+ (signal-peek current) by)))
    (define (make i)
      (define p (list-ref pages i))
      (if (element? p) p (p)))
    (define (said i) (kit-word 'of (number->string (add1 i)) (number->string n)))
    (define (dot i)
      (button (canvas (signal-map (lambda (now) (draw-dot (= i now))) current) #:width side #:height side
                      #:foreground 'accent #:border 'text-2)
              #:name (said i) #:style-class 'subtle #:role 'radio-button #:toggle? #t #:min-width 0 #:padding-x 3
              #:background "#00FFFFFF" #:border "#00FFFFFF"   ; the dot itself is filled or not
              #:checked? (signal-map (lambda (now) (= i now)) current)
              #:states (signal-map (lambda (now) (if (= i now) '(current) '())) current)
              #:on-change (lambda (_) (go! i))))
    (define name (or (hash-ref opts '#:name) (kit-word 'pages)))
    (pass column #:role 'group #:name name #:gap 8
          #:keys (hash 'page-up (lambda () (step! -1)) 'page-down (lambda () (step! 1)))
          (signal-view current make #:keep? #t #:grow 1)
          (row #:gap 6 #:align 'center #:align-self 'center
               (icon-button 'chevron-left #:name (kit-word 'previous-page)
                            #:enabled? (signal-map positive? current) #:action (lambda () (step! -1)))
               (row #:role 'radio-group #:roving 'horizontal #:name name (map dot (range n)))
               (icon-button 'chevron-right #:name (kit-word 'next-page)
                            #:enabled? (signal-map (lambda (i) (< i (sub1 n))) current) #:action (lambda () (step! 1))))
          (text (signal-map said current) #:style-class 'secondary #:align-self 'center #:live 'polite))))
