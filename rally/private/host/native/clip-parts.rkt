#lang racket/base
;; What every host does with a clip before it gives it to the system (layer 3; rally #380).
;;
;;   (made-parts clip)   (list (cons form value) ...): the forms with their values made, a picture as PNG bytes. It runs the
;;                       program's code, so a host calls it before anything atomic.
;;   (picture-from bs)   the picture in the bytes of a file, or #f for one that cannot be read or has more pixels than
;;                       current-picture-limit. In place of the bytes, (cons wide high) of a picture that the host itself found too
;;                       large. Not in a callback either
;;   (fits? form n [unit])  whether n characters, or bytes with unit 'bytes, that another program has of form are within the limits
;;                       current-text-limit and current-picture-limit. One that is not is logged. A host asks before it copies them; also in a callback
;;   (most-bytes form)   the bytes that one of form may have, or #f for any number
(require "../../tree/clipboard.rkt" (only-in "../../drawing/gfx.rkt" current-picture-limit read-picture write-picture))
(provide made-parts picture-from fits? most-bytes)

(define (made-parts c)
  (for/list ([form (in-list (clip-forms c))])
    (define v (clip-ref c form))
    (cons form (if (eq? form 'picture) (write-picture v 'png) v))))

(define (most-bytes form)
  (case form
    [(picture) (define most (current-picture-limit)) (and most (+ (* 4 most) 1048576))]     ; more than its pixels take with no packing
    [else (define most (current-text-limit)) (and most (* 4 most))]))                       ; UTF-8's longest character
(define (fits? form n [unit 'characters])
  (define most (if (eq? unit 'bytes) (most-bytes form) (current-text-limit)))
  (or (not most) (<= n most)
      (begin (log-warning "rally: ~a of ~a ~a was left out: ~a sets the limit" form n unit (if (eq? form 'picture) 'current-picture-limit 'current-text-limit))
             #f)))

(define (too-large wide high)
  (log-warning "rally: a picture of ~a x ~a pixels was left out: current-picture-limit is ~a" wide high (current-picture-limit))
  #f)
(define (picture-from bs)
  (with-handlers ([exn:fail? (lambda (e) (log-warning "rally: a picture could not be read: ~a" (exn-message e)) #f)])
    (if (pair? bs) (too-large (car bs) (cdr bs)) (read-picture bs #:too-large too-large))))
