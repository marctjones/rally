#lang racket/base
;; What every host does with a clip before it gives it to the system (layer 3; rally #380).
;;
;;   (made-parts clip)   (list (cons form value) ...): the forms with their values made, a picture as PNG bytes. It runs the
;;                       program's code, so a host calls it before anything atomic.
;;   (picture-from bs)   the picture in the bytes of a file, or #f for one that cannot be read or has more pixels than
;;                       current-picture-limit. In place of the bytes, (cons wide high) of a picture that the host itself found too
;;                       large. Not in a callback either
(require "../../tree/clipboard.rkt" (only-in "../../drawing/gfx.rkt" current-picture-limit read-picture write-picture))
(provide made-parts picture-from)

(define (made-parts c)
  (for/list ([form (in-list (clip-forms c))])
    (define v (clip-ref c form))
    (cons form (if (eq? form 'picture) (write-picture v 'png) v))))

(define (too-large wide high)
  (log-warning "rally: a picture of ~a x ~a pixels was left out: current-picture-limit is ~a" wide high (current-picture-limit))
  #f)
(define (picture-from bs)
  (with-handlers ([exn:fail? (lambda (e) (log-warning "rally: a picture could not be read: ~a" (exn-message e)) #f)])
    (if (pair? bs) (too-large (car bs) (cdr bs)) (read-picture bs #:too-large too-large))))
