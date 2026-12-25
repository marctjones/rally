#lang racket/base
;; The application of rally-bundled-pictures-test.rkt: it has a picture decoded apart, and writes what came of it into a file.
;;   bundled-picture-app PICTURE RESULT
(require racket/file racket/match "../rally/pictures.rkt" (only-in "../rally/private/drawing/picture.rkt" picture? picture-size))
(module+ main
  (match-define (vector from result) (current-command-line-arguments))
  (define worker (picture-worker))
  (define decoded (worker (file->bytes from) #f))
  (define damaged (worker #"no picture" #f))
  (define part (string-append result ".part"))
  (write-to-file (list (picture-worker-problem worker) (and (picture? decoded) (call-with-values (lambda () (picture-size decoded)) list)) damaged) part)
  (rename-file-or-directory part result))
