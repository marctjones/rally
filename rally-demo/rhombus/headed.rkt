#lang rally
;; A part in s-expressions, for stars.rhm and mixed.rkt
(provide headed)
(part (headed title content #:note [note #f])
  (column #:gap 6
    (text title #:font 'subtitle)
    content
    (when note (text note #:foreground 'text-2))))
