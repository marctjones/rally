#lang racket/base
;; Runs a Racket program as a process of its own, such as the samples' stand-ins for an assistant, and waits for its end: call it on a thread.
;;
;;   (run-apart program argument ...)   its exit status, 0 when all went well. What it says about errors goes to this program's error port, of whatever
;;                                      kind that is: a program started without a terminal, or a test, may have one that is no file
(require racket/contract/base racket/port compiler/find-exe)
(provide (contract-out [run-apart (->* (path-string?) #:rest (listof path-string?) byte?)]))

(define (run-apart program . arguments)
  (define errors (current-error-port))
  (define-values (p out in err) (apply subprocess #f #f (and (file-stream-port? errors) errors) (find-exe) program arguments))
  (close-output-port in)
  (when err
    (copy-port err errors)
    (close-input-port err))
  (subprocess-wait p)
  (close-input-port out)
  (subprocess-status p))
