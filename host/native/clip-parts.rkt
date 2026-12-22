#lang racket/base
;; What every host does with a clip before it gives it to the system (layer 3; rally #380).
;;
;;   (made-parts clip)   (list (cons form value) ...): the forms with their values made, a picture as PNG bytes. It runs the
;;                       program's code, so a host calls it before anything atomic.
;;   (picture-from bs)   the picture in the bytes of a file, or #f for one that cannot be read. Not in a callback either
(require "../../clipboard.rkt" (only-in "../../gfx.rkt" read-picture write-picture))
(provide made-parts picture-from)

(define (made-parts c)
  (for/list ([form (in-list (clip-forms c))])
    (define v (clip-ref c form))
    (cons form (if (eq? form 'picture) (write-picture v 'png) v))))

(define (picture-from bs)
  (with-handlers ([exn:fail? (lambda (e) (log-warning "rally: a picture could not be read: ~a" (exn-message e)) #f)])
    (read-picture bs)))
