#lang racket/base
;; An info bar (#232): a message at the top of a page, about what the page shows, which stays until it is dealt with.
;;
;;   (info-bar "This file is read-only." #:kind 'caution #:visible? locked?
;;             #:action (action 'copy "Edit a copy" #:run edit-copy) #:on-dismiss (lambda () (signal-set! locked? #f)))
;;
;; It comes and goes with #:visible?, as any element does, and never takes the focus. A screen reader says it when it
;; comes or changes: an error at once, the others when it has finished what it is saying.
(require racket/contract/base "../main.rkt" "../element.rkt" "words.rkt" "private/parts.rkt")
(provide info-bar)

(define info-bar
  (control-procedure 'info-bar stack-type #:without '(orientation gap padding align backdrop)
    (properties [kind 'info #:contract (or/c 'info 'success 'caution 'error)]
                [action #f #:contract (or/c #f action?)]
                [on-dismiss #f #:contract (or/c #f (takes/c (-> any)))])
    (lambda (opts pass message)
      (define kind (hash-ref opts '#:kind))
      (define action (hash-ref opts '#:action))
      (define on-dismiss (hash-ref opts '#:on-dismiss))
      (define color (if (eq? kind 'info) 'accent kind))
      (pass row #:gap 10 #:padding 8 #:align 'center #:live (if (eq? kind 'error) 'assertive 'polite)
            #:backdrop (ground #:fill 'surface #:line color #:radius 6)
            (icon (case kind [(info) 'info] [(success) 'checkmark-circle] [(caution) 'warning] [(error) 'error-circle])
                  #:name (kit-word kind) #:foreground color)
            (text message #:grow 1 #:wrap? #t)
            (and action (button #:action action))
            (and on-dismiss (icon-button 'dismiss #:name (kit-word 'dismiss) #:action on-dismiss))))))
