#lang racket/base
;; What a list says when there is nothing in it (#243): an icon, a line, a longer one and what to do about it.
;;
;;   (empty-state "No messages" #:icon 'document #:message "What people send you is shown here." #:action write)
;;   (list-or-empty messages (list-view ...) (empty-state ...))    the second while messages, any items, are none
(require racket/contract/base "../main.rkt" "../element.rkt")
(provide empty-state
         (contract-out [list-or-empty (-> (or/c items? signal?) element? element? element?)]))

(define empty-state
  (control-procedure 'empty-state stack-type #:without '(orientation gap padding align)
    (properties [icon #f #:contract (or/c #f symbol?)] [message #f #:contract (or/c #f string?)] [action #f #:contract (or/c #f action?)])
    (lambda (opts pass title)
      (define picture (hash-ref opts '#:icon))
      (define message (hash-ref opts '#:message))
      (define action (hash-ref opts '#:action))
      ;; a row that grows above and below: it stays in the middle of the room it is given
      (pass column #:align 'center #:gap 10 #:padding 16 #:grow 1
            (row #:grow 1)
            (and picture (icon picture #:size 40 #:foreground 'text-2))
            (text title #:style-class 'subtitle #:wrap? #t #:align 'center)
            (and message (text message #:style-class 'secondary #:wrap? #t #:align 'center #:max-width 360))
            (and action (button #:action action #:style-class 'accent))
            (row #:grow 1)))))

;; xs: items, or a signal of them
(define (list-or-empty xs full empty)
  (define none?
    (computed (lambda ()
                (define now (if (signal? xs) (signal-ref xs) xs))
                (define revision (items-revision now))
                (when revision (signal-ref revision))   ; so that a change of what is in them counts
                (zero? (items-count now)))))
  (column #:grow 1
          (column #:grow 1 #:visible? (signal-map not none?) full)
          (column #:grow 1 #:visible? none? empty)))
