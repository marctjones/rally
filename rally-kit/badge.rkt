#lang racket/base
;; A badge (#233): a count or a word on a small round ground, beside something or in a button.
;;
;;   (badge 3)   (badge unread #:kind 'error)   (badge "New" #:kind 'neutral)
;;   (button "Inbox" (badge unread))            a screen reader says "Inbox 3"
;;
;; Its text is an ordinary text, so it is part of what names the button it is in.
(require racket/contract/base "../rally/main.rkt" "../rally/element.rkt" "private/parts.rkt")
(provide badge)

(define-control badge stack-type #:without '(orientation gap padding align backdrop)
  (properties [kind 'accent #:contract (or/c 'accent 'neutral 'success 'caution 'error)]
              [most 99 #:contract exact-positive-integer?])
  (lambda (opts pass content)
    (define kind (hash-ref opts '#:kind))
    (define most (hash-ref opts '#:most))
    (define (shown v)
      (cond [(string? v) v]
            [(not (exact-nonnegative-integer? v)) (raise-argument-error 'badge "(or/c string? exact-nonnegative-integer?)" v)]
            [(> v most) (format "~a+" most)]
            [else (number->string v)]))
    (define (by-kind f) (if (signal? kind) (signal-map f kind) (f kind)))
    ;; an empty row at each side: the gap is the room between the words and the round ends
    (pass row #:gap 5 #:align 'center #:align-self 'center #:min-height 16
          #:backdrop (by-kind (lambda (k) (ground #:fill (if (eq? k 'neutral) 'control-pressed k) #:radius 'round)))
          (row)
          (text (if (signal? content) (signal-map shown content) (shown content))
                #:font 'caption #:foreground (by-kind (lambda (k) (if (eq? k 'neutral) 'text 'on-accent))))
          (row))))
