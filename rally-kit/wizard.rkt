#lang racket/base
;; Wizard steps (#237): a task done one step at a time, with Back and Next.
;;
;;   (wizard (list (wizard-step "Your name" (lambda () (name-page)) #:complete? (signal-map non-empty-string? name))
;;                 (wizard-step "Confirm" (lambda () (summary))))
;;           #:on-finish save!)
;;
;; Next waits until the step is complete. A step is made the first time it is shown and then kept, so Back finds what was
;; entered. Back and Next put the focus in the step they show. In a dialog, give it to `dialog` as its content.
(require racket/contract/base racket/list "../main.rkt" "../element.rkt" "words.rkt" "private/parts.rkt")
(provide wizard
         (contract-out
          [wizard-step (->* (string? (-> element?)) (#:complete? (or/c boolean? signal?)) wizard-step?)]
          [wizard-step? (-> any/c boolean?)]))

(struct step (title make complete))
(define (wizard-step title make #:complete? [complete #t]) (step title make complete))
(define (wizard-step? v) (step? v))

(define wizard
  (control-procedure 'wizard stack-type #:without '(orientation align)
    (properties [selection 0 #:contract exact-nonnegative-integer?]
                [on-change #f #:contract (or/c #f (takes/c (-> exact-nonnegative-integer? any)))]
                [on-finish #f #:contract (or/c #f (takes/c (-> any)))]
                [on-cancel #f #:contract (or/c #f (takes/c (-> any)))]
                [gap 12 #:contract (>=/c 0)])
    (lambda (opts pass steps)
      (unless (and (list? steps) (pair? steps) (andmap step? steps))
        (raise-argument-error 'wizard "(non-empty-listof wizard-step?)" steps))
      (define n (length steps))
      (define on-finish (hash-ref opts '#:on-finish))
      (define on-cancel (hash-ref opts '#:on-cancel))
      (define-values (current choose!) (choosing (hash-ref opts '#:selection) (hash-ref opts '#:on-change)))
      (define (last? i) (= i (sub1 n)))
      (define (ready-now)
        (define complete (step-complete (list-ref steps (signal-ref current))))
        (if (signal? complete) (signal-ref complete) complete))
      (define view (signal-view current (lambda (i) ((step-make (list-ref steps i)))) #:keep? #t #:grow 1))
      ;; the focus goes into the step that Back or Next shows, once it is there
      (define (go! i)
        (choose! i)
        (element-after-layout! view (lambda ()
                                      (define r (element-root-of view))
                                      (define first-stop (findf (lambda (e) (memq view (element-ancestors e))) (focus-order r)))
                                      (when first-stop (root-focus! r first-stop)))))
      (define (forward!)
        (define i (signal-peek current))
        (if (last? i) (when on-finish (on-finish)) (go! (add1 i))))
      (pass column #:gap (hash-ref opts '#:gap)
            (text (signal-map (lambda (i) (kit-word 'step (number->string (add1 i)) (number->string n) (step-title (list-ref steps i))))
                              current)
                  #:style-class 'heading #:live 'polite #:wrap? #t)
            (progress #:name (kit-word 'progress) #:value (signal-map (lambda (i) (/ (add1 i) n)) current))
            view
            (row #:gap 8 #:align 'center
                 (and on-cancel (button (kit-word 'cancel) #:action on-cancel))
                 (row #:grow 1)
                 (button (kit-word 'back) #:enabled? (signal-map positive? current)
                         #:action (lambda () (go! (sub1 (signal-peek current)))))
                 (button (signal-map (lambda (i) (kit-word (if (last? i) 'finish 'next))) current)
                         #:style-class 'accent #:enabled? (computed ready-now) #:action forward!))))))
